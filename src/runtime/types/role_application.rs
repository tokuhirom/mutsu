//! Which parameterizations of a role a type does.
//!
//! `role A[::X] does B[X]` makes `A[Int]` a `B[Int]` and nothing that does
//! `A[Int]` a `B[Str]`. Every spelling of the question (`~~`, `.does`,
//! `.^does`, a parameter's type) asks it here, of a class through the roles
//! its MRO composes, of a mixin through the roles mixed in, and of a role
//! through the roles it does itself (#23766).

use super::*;
use crate::meta_ns::MetaNs;
use crate::runtime::registration_class::type_value_name;

/// Where a parameterized constraint's base stands.
enum RoleBase {
    /// A role the program declared, by its registered name: the registry
    /// records everything that does it.
    Declared(String),
    /// Another type (`Positional`), which core values do by their shape.
    Core(String),
}

/// `R[Int]` out of `R[Int]\u{0}<argument identity>`, the key of a role mixed
/// in with arguments (`parameterized_mixin_role_key`).
// Cost: O(n), n = bytes of the name.
fn spelled_role(role: &str) -> &str {
    role.find("]\u{0}").map_or(role, |at| &role[..=at])
}

/// The base and the argument spellings of a role's name, none for a bare one.
/// A named argument (`does R[Int,Str,:value-type]`) is no part of the curried
/// role's identity: Rakudo names that role `R[Int,Str]`.
// Cost: O(n), n = bytes of the name.
fn role_and_arguments(role: &str) -> (&str, Vec<&str>) {
    match parse_generic_constraint(role) {
        Some((base, inner)) => (base, type_argument_spellings(inner)),
        None => (role, Vec::new()),
    }
}

/// The positional arguments spelled between a role's brackets.
// Cost: O(n), n = bytes of the spelling.
fn type_argument_spellings(inner: &str) -> Vec<&str> {
    split_generic_args(inner)
        .into_iter()
        .filter(|arg| !arg.is_empty() && !super::type_matching::is_named_type_arg_spelling(arg))
        .collect()
}

impl Interpreter {
    /// Whether the role `base` applied to `actual` satisfies `base[expected]`.
    // Cost: O(a * d), a = type arguments, d = depth of a type hierarchy.
    fn role_arguments_satisfy(&self, base: &str, actual: &[Value], expected: &[Value]) -> bool {
        self.parametric_args_conform(base, actual, expected)
            || (actual.len() == expected.len()
                && actual.iter().zip(expected).all(|(a, e)| {
                    // A value argument (`role R[$x]`, composed as `R[42]`) is
                    // recorded by its spelling only.
                    self.parametric_arg_subtypes(a, e) || type_value_name(a) == type_value_name(e)
                }))
    }

    /// `spec`, written in the declaration of a role with these parameters,
    /// for the arguments bound to them.
    // Cost: O(n * p), n = bytes of the spelling, p = parameters.
    fn substitute_role_parameters(&self, spec: &str, bound: &[(String, Value)]) -> Value {
        let bare = spec.trim().trim_start_matches("::");
        if let Some((_, value)) = bound.iter().find(|(name, _)| name == bare) {
            return value.clone();
        }
        let Some((base, inner)) = parse_generic_constraint(bare) else {
            return self.type_arg_value_from_name(bare);
        };
        let args: Vec<String> = split_generic_args(inner)
            .into_iter()
            .map(|arg| type_value_name(&self.substitute_role_parameters(arg, bound)))
            .collect();
        self.type_arg_value_from_name(&format!("{base}[{}]", args.join(",")))
    }

    /// Whether the role `base` applied to `args` is, or does through the roles
    /// it is declared with, `target`: applied to `expected`, or in any way at
    /// all when that is `None`.
    // Cost: O(r * a * d), r = roles reached, a = type arguments of one,
    // d = depth of a type hierarchy.
    pub(in crate::runtime) fn role_application_does(
        &self,
        base: &str,
        args: &[Value],
        target: &str,
        expected: Option<&[Value]>,
    ) -> bool {
        let mut pending = vec![(base.to_string(), args.to_vec())];
        let mut seen: Vec<(String, Vec<Value>)> = Vec::new();
        while let Some((base, args)) = pending.pop() {
            if base == target
                && expected
                    .is_none_or(|expected| self.role_arguments_satisfy(&base, &args, expected))
            {
                return true;
            }
            let declared = self
                .types
                .registry()
                .role_candidates
                .get(&base)
                .and_then(|candidates| {
                    candidates
                        .iter()
                        .find(|c| c.type_params.len() == args.len())
                        .map(|c| (c.type_params.clone(), c.parents.clone()))
                });
            // A core role hands its argument on: `Buf[uint8]` is a
            // `Blob[uint8]`.
            let (params, parents) = declared.unwrap_or_else(|| {
                let parents = Registry::builtin_role_parents(&base);
                (
                    vec!["T".to_string()],
                    parents.iter().map(|parent| parent.to_string()).collect(),
                )
            });
            let bound: Vec<(String, Value)> = params.into_iter().zip(args.iter().cloned()).collect();
            for parent in parents {
                let parent = self.substitute_role_parameters(&parent, &bound);
                let next = match parent.view() {
                    ValueView::ParametricRole {
                        base_name,
                        type_args,
                    } => (base_name.resolve(), type_args.to_vec()),
                    _ => (type_value_name(&parent), Vec::new()),
                };
                if !seen.contains(&next) {
                    seen.push(next.clone());
                    pending.push(next);
                }
            }
        }
        false
    }

    /// Whether `base[args]` does the role `target`, however `target` is
    /// applied. The declaration of `base` that takes so many arguments
    /// answers (`role U[::T] {}; role U[::T, ::V] does R {}`: `U[Int]` does
    /// no `R`); any of them does when none is written for that number, as one
    /// with a default or a slurpy parameter.
    // Cost: as `role_application_does`, plus O(c), c = declarations of `base`.
    pub(in crate::runtime) fn curried_role_does(
        &self,
        base: &str,
        args: &[Value],
        target: &str,
    ) -> bool {
        if self.role_application_does(base, args, target, None) {
            return true;
        }
        let decided = self
            .types
            .registry()
            .role_candidates
            .get(base)
            .is_some_and(|candidates| candidates.iter().any(|c| c.type_params.len() == args.len()));
        !decided && self.types.role_is_subtype(base, target)
    }

    /// Whether a class of `class_name`'s MRO composes `target[expected]`.
    // Cost: O(m * r * a * d), m = MRO length, the rest as
    // `role_application_does`.
    fn class_does_role_application(
        &mut self,
        class_name: &str,
        target: &str,
        expected: &[Value],
    ) -> bool {
        let mut composed: Vec<String> = Vec::new();
        let mro = self.types.class_mro(class_name);
        {
            let registry = self.types.registry();
            let own = (!mro.iter().any(|class| class.as_str() == class_name)).then_some(class_name);
            for class in own.into_iter().chain(mro.iter().map(|class| class.as_str())) {
                if let Some(roles) = registry.class_composed_roles.get(class) {
                    composed.extend(roles.iter().map(|role| spelled_role(role).to_string()));
                }
            }
        }
        composed.iter().any(|role| {
            let (base, args) = role_and_arguments(role);
            let args: Vec<Value> = args
                .into_iter()
                .map(|arg| self.type_arg_value_from_name(arg))
                .collect();
            self.role_application_does(base, &args, target, Some(expected))
        })
    }

    /// Whether a role mixed into a value satisfies `target[expected]`.
    // Cost: O(k * r * a * d), k = entries of the mixin, the rest as
    // `role_application_does`.
    fn mixin_does_role_application(
        &self,
        mixins: &crate::value::MixinOverrides,
        target: &str,
        expected: &[Value],
    ) -> bool {
        let prefix = MetaNs::Role.str_key_for_str("");
        mixins.keys().any(|key| {
            let Some(role) = key.strip_prefix(prefix) else {
                return false;
            };
            let (base, spelled) = role_and_arguments(spelled_role(role));
            let args = match mixins
                .get(MetaNs::RoleTypeargs.str_key_for_str(base))
                .map(Value::view)
            {
                Some(ValueView::Array(items, ..)) if spelled.is_empty() => {
                    crate::value::positional_role_args(&items)
                }
                _ => spelled
                    .into_iter()
                    .map(|arg| self.type_arg_value_from_name(arg))
                    .collect(),
            };
            self.role_application_does(base, &args, target, Some(expected))
        })
    }

    /// The registered role, or core type, that the base of a parameterized
    /// constraint names.
    // Cost: O(d), d = depth of the current package.
    fn parameterized_role_base(&self, base: &str) -> RoleBase {
        let declared = if self.types.has_role(base) {
            Some(base.to_string())
        } else {
            self.resolve_role_key(base)
                .filter(|resolved| self.types.has_role(resolved))
        };
        match declared {
            Some(name) => RoleBase::Declared(name),
            None => RoleBase::Core(base.to_string()),
        }
    }

    /// Whether `value` does the role `base` applied to `expected`. `None` when
    /// the registry does not settle it: a core value, or a type that stands
    /// for another one (a subset).
    // Cost: as `class_does_role_application`.
    pub(in crate::runtime) fn does_parameterized_role(
        &mut self,
        base: &str,
        expected: &[Value],
        value: &Value,
    ) -> Option<bool> {
        let class = match value.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            ValueView::Package(name) => {
                let name = name.resolve();
                if self.has_type_direct(&name) {
                    name
                } else {
                    self.resolve_lexical_type_key(&name).unwrap_or(name)
                }
            }
            ValueView::Mixin(inner, mixins) => {
                let target = match self.parameterized_role_base(base) {
                    RoleBase::Declared(target) | RoleBase::Core(target) => target,
                };
                if self.mixin_does_role_application(mixins, &target, expected) {
                    return Some(true);
                }
                let inner = inner.as_ref().clone();
                return self
                    .does_parameterized_role(base, expected, &inner)
                    .filter(|does| *does);
            }
            _ => return None,
        };
        let role = self.parameterized_role_base(base);
        let (RoleBase::Declared(target) | RoleBase::Core(target)) = &role;
        if self.class_does_role_application(&class, target, expected) {
            return Some(true);
        }
        let (own, args) = role_and_arguments(&class);
        if self.types.has_role(own) {
            let args: Vec<Value> = args
                .into_iter()
                .map(|arg| self.type_arg_value_from_name(arg))
                .collect();
            if self.role_application_does(own, &args, target, Some(expected)) {
                return Some(true);
            }
        }
        let registry = self.types.registry();
        let settled = matches!(role, RoleBase::Declared(_))
            && !registry.subsets.contains_key(&class)
            && (registry.classes.contains_key(&class) || registry.roles.contains_key(own));
        settled.then_some(false)
    }

    /// [`Self::does_parameterized_role`] for the arguments spelled between the
    /// constraint's brackets.
    // Cost: as `does_parameterized_role`, plus O(n), n = bytes of the spelling;
    // one type check for a buffer.
    pub(in crate::runtime) fn does_spelled_role(
        &mut self,
        base: &str,
        inner: &str,
        value: &Value,
    ) -> Option<bool> {
        // A `Buf[T]`, `Blob[T]` or `CArray[T]` does `Positional[T]`.
        if base == "Positional"
            && let ValueView::Instance { class_name, .. } = value.view()
            && crate::runtime::utils::is_native_elems_class(class_name.as_str())
        {
            let element = crate::value::value_buf::buf_elem_type_name(class_name.as_str());
            return Some(self.type_matches_value(inner, &Value::package(Symbol::intern(&element))));
        }
        let expected: Vec<Value> = type_argument_spellings(inner)
            .into_iter()
            .map(|arg| self.type_arg_value_from_name(arg))
            .collect();
        self.does_parameterized_role(base, &expected, value)
    }
}
