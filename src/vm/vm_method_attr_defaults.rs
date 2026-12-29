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
            .filter(|k| !k.contains('\0'))
            .collect();
        for attr_name in attr_names {
            if let Some((class, def)) =
                self.attr_default_for_call(owner_class, receiver_class, has_defaults, attr_name)
            {
                self.types
                    .set_attr_var_defaults(Symbol::intern(class), attr_name, def);
            }
        }
        self.types
            .note_attr_var_defaults_current(owner_sym, receiver_sym);
    }

    /// Register the `is default(...)` of the attributes of `role`, one of
    /// whose methods is about to run on a value the role is mixed into: no
    /// class composed them (#25505).
    // Cost: O(1) in a program without a role attribute that has a default;
    // else O(a), a = attributes of `role`, plus the evaluation of a default
    // that names a parameter of the role.
    pub(super) fn register_mixed_in_attr_defaults(&mut self, role: Symbol) {
        let names: Vec<String> = {
            let registry = self.types.registry();
            let defaults = &registry.role_attribute_default_exprs;
            if defaults.is_empty() {
                return;
            }
            let Some(def) = registry.roles.get(role.as_str()) else {
                return;
            };
            def.attributes
                .iter()
                .filter(|attr| {
                    defaults.contains_key(&(role.as_str().to_string(), attr.name.clone()))
                })
                .map(|attr| attr.name.clone())
                .collect()
        };
        for name in names {
            if let Some(default) = self.role_attr_cell_default(role.as_str(), &name) {
                self.types.set_attr_var_defaults(role, &name, default);
            }
        }
    }

    /// The default among those `registered` for attributes spelled `name`
    /// that belongs to the attribute of the current `self`: that of the class
    /// or role whose method is running where it declares the attribute, else
    /// that of the nearest class of `self` that has one.
    // Cost: O(c) when the running method's class has it, c = classes in
    // `registered`; else O(d * (c + a)), d = ancestors of the class of
    // `self`, a = attributes each declares.
    pub(crate) fn own_attr_default<'a>(
        &self,
        name: &str,
        registered: &'a [(Symbol, Value)],
    ) -> Option<&'a Value> {
        let of = |class: Symbol| {
            registered
                .iter()
                .find(|(owner, _)| *owner == class)
                .map(|(_, value)| value)
        };
        let self_val = self.get_env_self();
        let class = match &self_val {
            Some(self_val) => match self.attr_declaring_start(self_val) {
                Some(class) => class,
                // A block a role's method made, run after that returned.
                None => return mixed_in_default(self_val, registered),
            },
            None => self.types.method_class_stack_top_sym()?,
        };
        let private = name.trim_start_matches(['@', '%', '&']);
        let class = self.attr_declaring_class(class, private);
        if let Some(default) = of(class) {
            return Some(default);
        }
        let bare = private.trim_start_matches(['!', '.']);
        for class in self.types.mro_syms_readonly(class.as_str()).iter() {
            if let Some(default) = of(*class) {
                return Some(default);
            }
            // The attribute meant is this class's, which has none.
            if self.types.class_declares_own_attribute(*class, bare) {
                return None;
            }
        }
        None
    }
}

/// The first of the `registered` defaults that belongs to a role mixed into
/// `value`.
// Cost: O(m * c), m = mixin layers, c = entries of `registered`.
fn mixed_in_default<'a>(value: &Value, registered: &'a [(Symbol, Value)]) -> Option<&'a Value> {
    let ValueView::Mixin(inner, mixins) = value.view() else {
        return None;
    };
    registered
        .iter()
        .find(|(role, _)| {
            mixins.contains_key(crate::meta_ns::MetaNs::Role.str_key_for_str(role.as_str()))
        })
        .map(|(_, default)| default)
        .or_else(|| mixed_in_default(&inner, registered))
}

impl crate::runtime::type_state::TypeState {
    /// Whether the class `class` itself declares an attribute named `bare`.
    // Cost: O(a), a = attributes the class declares.
    pub(crate) fn class_declares_own_attribute(&self, class: Symbol, bare: &str) -> bool {
        self.registry()
            .classes
            .get(class.as_str())
            .is_some_and(|def| def.attributes.iter().any(|attr| attr.name == bare))
    }
}
