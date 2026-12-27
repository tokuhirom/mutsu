//! `Mu`'s `can`, `does` and `isa` of a `Mixin` (a value with roles mixed in
//! by `but`/`does`), the handlers of `Mu`'s `MIXIN_SELF` late rows
//! (ADR-11276 §9.233). Each answers the mixin as itself: its roles, their
//! methods and the enum values mixed in, then the value they are mixed into.

use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

impl Interpreter {
    /// A mixin TYPE OBJECT (`Str but R`, the composed type `Str+{R}`) taken
    /// apart into what a value must be to be one: its base type object, then
    /// each role mixed in (a parameterized one with its arguments). `None`
    /// for anything else, a role's pun (whose base is one of its own roles)
    /// included. Shared by smartmatch and `Mu.does` (#21438).
    // Cost: O(k log k), k = keys of the mixin map.
    /// Whether a mixin of `base` with `mixins` is a mixin TYPE OBJECT, the
    /// case [`Self::mixin_type_object_parts`] takes apart: a package base with
    /// a mixed-in role other than itself.
    // Cost: O(r), r = mixin entries.
    pub(crate) fn is_mixin_type_object(
        base: &Value,
        mixins: &crate::value::MixinOverrides,
    ) -> bool {
        let ValueView::Package(name) = base.view() else {
            return false;
        };
        let name = name.as_str();
        mixins.keys().any(|k| {
            k.strip_prefix("__mutsu_role__")
                .is_some_and(|role| role != name)
        })
    }

    pub(crate) fn mixin_type_object_parts(value: &Value) -> Option<Vec<Value>> {
        let ValueView::Mixin(base, mixins) = value.view() else {
            return None;
        };
        let ValueView::Package(name) = base.view() else {
            return None;
        };
        let name = name.resolve();
        if !mixins.keys().any(|k| {
            k.strip_prefix("__mutsu_role__")
                .is_some_and(|role| role != name.as_str())
        }) {
            return None;
        }
        let mut parts = vec![base.as_ref().clone()];
        parts.extend(
            Self::mixin_role_applications(mixins)
                .into_iter()
                .map(|(role, args)| match args {
                    Some(args) if !args.is_empty() => {
                        Value::parametric_role(Symbol::intern(&role), args)
                    }
                    _ => Value::package(Symbol::intern(&role)),
                }),
        );
        Some(parts)
    }

    /// `Mu.can($name)` of a mixin: the methods the inner value's type
    /// declares, a method only the mixin carries, then the methods of every
    /// role mixed in. `None` when `target` is not a mixin.
    // Cost: O(m + r * k), m = classes in the inner value's MRO, r = roles
    // mixed in, k = candidates of the name per role.
    pub(crate) fn mixin_can(&mut self, target: &Value, arg: &Value) -> Option<Value> {
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return None;
        };
        let method_name = arg.to_string_value();
        // A method `.^add_method` installed on this composition (#20956).
        if let Some(added) = mixins.added_method(&method_name) {
            return Some(Value::array(vec![added]));
        }
        // First collect from the inner value's MRO
        let mut results = self.collect_can_methods(inner, &method_name);
        // Also check mixin-specific methods
        if (mixins.contains_key(&method_name)
            || mixins.contains_key(MetaNs::Attr.str_key_for_str(&method_name)))
            && results.is_empty()
        {
            results.push(Value::routine_parts(
                crate::sym!("Mixin"),
                Symbol::intern(&method_name),
                false,
            ));
        }
        for role_name in mixins.keys().filter_map(|key| {
            key.strip_prefix("__mutsu_role__")
                .map(|name| name.to_string())
        }) {
            // The candidate this mixin was built from, not the name's
            // registry entry: a role group (`role R[\u] {...}` beside a
            // bare `role R {...}`) keeps the last-declared body there.
            if let Some(role) = self.types.role_def_for_mixin_role(mixins, &role_name)
                && let Some(defs) = role.methods.get(&method_name)
            {
                for def in defs {
                    results.push(Value::make_sub(
                        Symbol::intern(&role_name),
                        Symbol::intern(&method_name),
                        def.params.clone(),
                        def.param_defs.clone(),
                        (*def.body).clone(),
                        def.is_rw,
                        crate::env::Env::new(),
                    ));
                }
            }
        }
        self.methods_of_mixed_in_class(target, &method_name, &mut results);
        self.mixin_of_can_entry(target, &method_name, &mut results);
        Some(Value::array(results))
    }

    /// `Mu.does($type)` of a mixin: a curried role or a role mixed in, else
    /// the inner value's own type check (a value argument stands for its
    /// type). `None` when `target`
    /// is not a mixin.
    // Cost: O(r + t), r = keys of the mixin, t = the type check of the
    // inner value.
    pub(crate) fn mixin_does(&mut self, target: &Value, arg: &Value) -> Option<Value> {
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return None;
        };
        // A key naming a mixed-in enum VALUE (`7 but Red` stores `Color =>
        // Red`) is the value's accessor, not a role: the mixin does not do the
        // enum's type (rakudo: `(7 but Red).does(Color)` is False).
        let mixes_role = |name: &str| {
            crate::value::types::mixin_key_is_type(inner, mixins, name)
                && mixins.get(name).is_some_and(|v| {
                !matches!(v.view(), ValueView::Enum { enum_type, .. } if enum_type.as_str() == name)
            })
        };
        let does = match arg.view() {
            // An enum value stands for its type, as any value does (#20631).
            ValueView::Enum { enum_type, .. } => {
                self.type_matches_value(enum_type.as_str(), target)
            }
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => {
                let positional = crate::value::positional_role_args(type_args);
                self.does_parameterized_role(base_name.as_str(), &positional, target) == Some(true)
            }
            ValueView::Package(name) => {
                // What a `role { ... }` expression gave names one declaration.
                let n = self.types.role_group_name(name.as_str());
                let base = n.split('[').next().unwrap_or(&n);
                mixes_role(&n)
                    || mixes_role(base)
                    || mixins.contains_key(MetaNs::Role.str_key_for_str(&n))
                    || mixins.contains_key(MetaNs::Role.str_key_for_str(base))
                    || self.type_matches_value(&n, target)
            }
            ValueView::Instance { class_name, .. } => {
                self.type_matches_value(class_name.as_str(), target)
            }
            // Any other value stands for its type, a string included: `Mu.does`
            // never looks a role up by name (rakudo: `(42 but R).does("R")` is
            // False, `.does(42)` asks about `Int`) (#20631).
            _ => self.type_matches_value(crate::runtime::value_type_name(arg), target),
        };
        Some(Value::truth(does))
    }

}

impl crate::runtime::type_state::TypeState {
    /// `Mu.isa($type)` of a mixin: never a bare role mixed in, otherwise the
    /// inner value's class chain. `None` when `target` is not a mixin.
    // Cost: O(d), d = depth of the inner value's class chain.
    pub(crate) fn mixin_isa(&mut self, target: &Value, arg: &Value) -> Option<Value> {
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return None;
        };
        // `R.^pun` (a role's pun) is the concrete class the role
        // generates for its instances, wrapped as `Mixin(Package(role),
        // {__mutsu_role__role: ...})` (see `punned_role_type_object`).
        // It stringifies the same as the bare role name, but unlike the
        // bare role it IS a real class — `raku` accepts `.isa(R.^pun)`
        // while rejecting `.isa(R)` (see "Roles are excluded" below).
        // Unwrap it here so `target_name` resolves from the pun's inner
        // Package/Instance, and skip the role-exclusion rule for it.
        let (target_name, is_bare_role_arg) = match arg.view() {
            ValueView::Package(name) => (name.resolve(), true),
            ValueView::Str(name) => (name.to_string(), false),
            ValueView::Instance { class_name, .. } => (class_name.resolve(), false),
            ValueView::Mixin(pun_inner, _) => {
                let name = match pun_inner.view() {
                    ValueView::Package(name) => name.resolve(),
                    ValueView::Instance { class_name, .. } => class_name.resolve(),
                    _ => arg.to_string_value(),
                };
                (name, false)
            }
            _ => (arg.to_string_value(), false),
        };
        // Roles are excluded from isa checks, but only when the argument
        // is literally the bare role (a `Package`) — not its pun.
        if is_bare_role_arg {
            let role_key = MetaNs::Role.owned_key_for_str(&target_name);
            if mixins.contains_key(&role_key) {
                return Some(Value::FALSE);
            }
        }
        // Delegate to inner value's isa check using class MRO
        let result = match inner.as_ref().view() {
            ValueView::Instance { class_name, .. } => self
                .class_mro(class_name.as_str())
                .contains(&crate::symbol::Symbol::intern(&target_name)),
            _ => {
                inner.isa_check(&target_name)
                    || self
                        .mixin_role_classes(mixins)
                        .contains(&Symbol::intern(&target_name))
            }
        };
        Some(Value::truth(result))
    }
}

impl Interpreter {
    /// What a method that takes its invocant as an item, or as a list of one,
    /// answers for a scalar with roles mixed in (`(5 but R).self`,
    /// `("a" but R).sort`): the value with its roles, not the bare one the
    /// roles are mixed into. `None` for any other method, and for a list, a
    /// hash or an instance of a class.
    // Cost: O(1) for an item; the method's own on a list of one otherwise.
    pub(super) fn mixed_scalar_as_item(
        &mut self,
        target: &Value,
        inner: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !(inner.is_builtin_scalar() || matches!(inner.view(), ValueView::Enum { .. })) {
            return None;
        }
        match method {
            "self" | "item" | "head" | "tail" | "min" | "max" | "tree" => Some(Ok(target.clone())),
            // An enum value picks from its enum.
            "pick" | "roll" if !matches!(inner.view(), ValueView::Enum { .. }) => {
                Some(Ok(target.clone()))
            }
            "WHICH" => Some(Ok(crate::builtins::methods_0arg::which::which_of(target))),
            "Slip" | "cache" | "reverse" | "sort" | "unique" | "values" => {
                let list = Value::array(vec![target.clone()]);
                Some(self.call_method_with_values(list, method, Vec::new()))
            }
            _ => None,
        }
    }
}
