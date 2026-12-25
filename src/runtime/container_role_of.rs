//! `.of` of a type that composes `Positional[V]` / `Associative[V, K]`.
//!
//! The role's type argument is the answer, wherever the composition happens:
//! directly (`class A does Positional[Int]`), through a parametric role that
//! passes its own parameter on (`role R[::T] does Positional[T]`;
//! `class B does R[Str]` answers `Str`), and on a type object as well as on an
//! instance. Upstream NativeCall's `CArray[uint8].of` is the last shape: its
//! `^parameterize` mixes in `IntTypedCArray[uint8]`, which `does
//! Positional[TValue]` (#11726).

use super::*;

/// How deep a chain of roles passing a parameter on is followed. A cycle is
/// not composable, so this only bounds a pathological registry.
const MAX_ROLE_DEPTH: usize = 16;

impl Interpreter {
    /// The value type of the container role `class_name` (or a class in its
    /// MRO) composes, if any.
    // Cost: O(m * r * d), m = classes in the MRO, r = roles each composes,
    // d = role chain depth (bounded by MAX_ROLE_DEPTH).
    pub(crate) fn composed_container_role_value_type(
        &mut self,
        class_name: &str,
    ) -> Option<String> {
        self.composed_container_role_arg(class_name, 0)
    }

    /// The key type (`keyof`) of the `Associative[V, K]` that `class_name` (or
    /// a class in its MRO) composes: `Str(Any)` when the role names no key.
    // Cost: as `composed_container_role_value_type`.
    pub(crate) fn composed_container_role_key_type(&mut self, class_name: &str) -> Option<String> {
        self.composed_container_role_arg(class_name, 1)
    }

    fn composed_container_role_arg(&mut self, class_name: &str, index: usize) -> Option<String> {
        let mro = self.types.class_mro(class_name);
        let mut classes: Vec<String> = mro.iter().map(|s| s.resolve()).collect();
        if !classes.iter().any(|c| c == class_name) {
            classes.insert(0, class_name.to_string());
        }
        for class in &classes {
            // A parameterized builtin container parent (`is Hash[V, K]`,
            // `is Array[V]`) names the types itself (#20753). The MRO is
            // walked in order, so a role a subclass composes wins.
            if let Some((base, rest)) = class.split_once('[')
                && let Some(inner) = rest.strip_suffix(']')
                && let Some(base) = self.parameterized_container_base(base)
            {
                let args = parse_args(inner);
                return match (base, index) {
                    ("Hash" | "Map", 1) => {
                        Some(args.get(1).cloned().unwrap_or_else(|| "Str(Any)".to_string()))
                    }
                    (_, 0) => args.into_iter().next(),
                    _ => None,
                };
            }
            let roles = self
                .types.registry()
                .class_composed_roles
                .get(class.as_str())
                .cloned()
                .unwrap_or_default();
            for role in roles {
                if let Some(value_type) = self.role_spelling_arg(&role, 0, index) {
                    return Some(value_type);
                }
            }
        }
        None
    }

    /// The built-in container whose type arguments `head[...]` spells: `head`
    /// itself, or the one the user class `head` inherits from.
    // Cost: O(m), m = classes in the MRO of `head`.
    fn parameterized_container_base(&self, head: &str) -> Option<&'static str> {
        let builtin = |name: &str| ["Hash", "Array", "Map", "List"].into_iter().find(|b| *b == name);
        builtin(head).or_else(|| {
            if !self.types.has_class(head) {
                return None;
            }
            self.types
                .class_mro(head)
                .iter()
                .find_map(|class| builtin(class.as_str()))
        })
    }

    /// The container value type a role spelled `role` (`Positional[Int]`,
    /// `R[Str]`) supplies.
    // Cost: as `composed_container_role_value_type`, for one role.
    pub(crate) fn role_spelling_value_type(&self, role: &str, depth: usize) -> Option<String> {
        self.role_spelling_arg(role, depth, 0)
    }

    /// Argument `index` of the `Positional`/`Associative` a role spelled
    /// `role` supplies (0 the value type, 1 `Associative`'s key type).
    // Cost: as `role_spelling_value_type`.
    fn role_spelling_arg(&self, role: &str, depth: usize, index: usize) -> Option<String> {
        if depth > MAX_ROLE_DEPTH {
            return None;
        }
        let (base, args) = match role.split_once('[') {
            Some((base, rest)) => (base, rest.strip_suffix(']').map(parse_args)),
            None => (role, None),
        };
        if base == "Associative" && index == 1 {
            // `Associative[V]` and a bare `Associative` key on `Str(Any)`.
            let key = args.and_then(|a| a.into_iter().nth(1));
            return Some(key.unwrap_or_else(|| "Str(Any)".to_string()));
        }
        if matches!(base, "Associative" | "Positional") {
            return args.and_then(|a| a.into_iter().nth(index));
        }
        // A role's own parents, with its type parameters bound to `args`.
        let (params, parents) = {
            let reg = self.types.registry();
            (
                reg.role_type_params.get(base).cloned().unwrap_or_default(),
                reg.role_parents.get(base).cloned().unwrap_or_default(),
            )
        };
        let args = args.unwrap_or_default();
        for parent in parents {
            let bound = substitute_role_params(&parent, &params, &args);
            if let Some(value_type) = self.role_spelling_arg(&bound, depth + 1, index) {
                return Some(value_type);
            }
        }
        None
    }
}

fn parse_args(inner: &str) -> Vec<String> {
    super::registration_class::parse_role_type_args(inner)
}

/// `parent` (`Positional[T]`) with each argument that names one of the role's
/// type parameters (`::T` / `T`) replaced by the argument it was given.
// Cost: O(a * p), a = parent's arguments, p = role parameters.
fn substitute_role_params(parent: &str, params: &[String], args: &[String]) -> String {
    let Some((base, rest)) = parent.split_once('[') else {
        return parent.to_string();
    };
    let Some(inner) = rest.strip_suffix(']') else {
        return parent.to_string();
    };
    let bound: Vec<String> = parse_args(inner)
        .into_iter()
        .map(|arg| {
            params
                .iter()
                .position(|p| p.trim_start_matches("::") == arg)
                .and_then(|i| args.get(i).cloned())
                .unwrap_or(arg)
        })
        .collect();
    format!("{base}[{}]", bound.join(","))
}
