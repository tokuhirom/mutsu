use super::super::*;
use crate::symbol::Symbol;
use crate::value::ValueView;

impl Interpreter {

    /// Check if `lhs` type arg is a subtype of `rhs` type arg for parametric role subtyping.
    /// E.g., Package("C2") subtypes Package("C1") if C2 isa C1.
    pub(in crate::runtime) fn parametric_arg_subtypes(&self, lhs: &Value, rhs: &Value) -> bool {
        match (lhs.view(), rhs.view()) {
            // Both are packages (type objects): check class hierarchy
            (ValueView::Package(l_name), ValueView::Package(r_name)) => {
                if l_name == r_name {
                    return true;
                }
                let l_resolved = l_name.resolve();
                let r_resolved = r_name.resolve();
                // A definiteness smiley narrows its type: `R[Int:D]` and
                // `R[Int:U]` are both `R[Int]`, but `R[Int]` is not `R[Int:D]`,
                // nor is `R[Int:D]` an `R[Cool:D]` (as in rakudo).
                let (l_base, l_smiley) = crate::runtime::types::strip_type_smiley(&l_resolved);
                let (r_base, r_smiley) = crate::runtime::types::strip_type_smiley(&r_resolved);
                let definite = |smiley: Option<&str>| smiley.is_some_and(|s| s != ":_");
                if definite(r_smiley) {
                    return false;
                }
                if l_smiley.is_some() || r_smiley.is_some() {
                    return self.parametric_arg_subtypes(
                        &Value::package(Symbol::intern(l_base)),
                        &Value::package(Symbol::intern(r_base)),
                    );
                }
                // `Array[Int]` as an argument of its own.
                if let (Some((l_base, l_args)), Some((r_base, r_args))) = (
                    Self::parse_parametric_type_name(&l_resolved),
                    Self::parse_parametric_type_name(&r_resolved),
                ) {
                    let l_args: Vec<&str> = l_args.iter().map(|arg| &**arg).collect();
                    let r_args: Vec<&str> = r_args.iter().map(|arg| &**arg).collect();
                    return self.parametric_arg_subtypes(
                        &Value::package(Symbol::intern(&l_base)),
                        &Value::package(Symbol::intern(&r_base)),
                    ) && self.type_argument_names_conform(&r_base, &l_args, &r_args);
                }
                if crate::native_types::is_boxed_for_native(&r_resolved, &l_resolved) {
                    return false;
                }
                // Built-in type hierarchy relationships (e.g. Int <: Cool <: Any)
                if Self::type_matches(&r_resolved, &l_resolved) {
                    return true;
                }
                // Check if l_name is a subclass of r_name
                if let Some(class_def) = self.types.registry().classes.get(&l_resolved) {
                    if class_def.parents.iter().any(|p| p == &r_resolved) {
                        return true;
                    }
                    // Transitive: check if any parent subtypes r_name
                    for parent in &class_def.parents {
                        if self
                            .parametric_arg_subtypes(&Value::package(Symbol::intern(parent)), rhs)
                        {
                            return true;
                        }
                    }
                }
                // A subset is narrower than its base, and a class than the
                // roles it does.
                let subset_base = self
                    .types
                    .registry()
                    .subsets
                    .get(&l_resolved)
                    .map(|subset| subset.base.clone());
                if let Some(base) = subset_base {
                    return self
                        .parametric_arg_subtypes(&Value::package(Symbol::intern(&base)), rhs);
                }
                self.nominal_type_conforms(l_name, r_name)
            }
            // Both are parametric roles: recursively check
            (
                ValueView::ParametricRole {
                    base_name: lb,
                    type_args: la,
                },
                ValueView::ParametricRole {
                    base_name: rb,
                    type_args: ra,
                },
            ) => {
                if la.len() != ra.len()
                    || (lb != rb
                        && !self
                            .parametric_arg_subtypes(&Value::package(lb), &Value::package(rb)))
                {
                    return false;
                }
                la.iter()
                    .zip(ra.iter())
                    .all(|(l, r)| self.parametric_arg_subtypes(l, r))
            }
            // A parameterized class against a role it does (`Array[Int]` and
            // `Positional[Int]`).
            (
                ValueView::Package(l_name),
                ValueView::ParametricRole {
                    base_name,
                    type_args,
                },
            ) if l_name.as_str().ends_with(']') => {
                let Some((l_base, l_args)) = Self::parse_parametric_type_name(l_name.as_str())
                else {
                    return false;
                };
                let mut l_args: Vec<Value> = l_args
                    .iter()
                    .map(|arg| self.type_arg_value_from_name(arg))
                    .collect();
                // The default type of a `Hash` is no argument of its role.
                if l_base == "Hash" && base_name == crate::sym!("Associative") {
                    l_args.truncate(2);
                }
                self.parametric_arg_subtypes(
                    &Value::package(Symbol::intern(&l_base)),
                    &Value::package(base_name),
                ) && self.parametric_args_conform(base_name.as_str(), &l_args, type_args)
            }
            // A parameterized role is what its bare group is.
            (ValueView::ParametricRole { base_name, .. }, ValueView::Package(_)) => {
                self.parametric_arg_subtypes(&Value::package(base_name), rhs)
            }
            // A named role parameter's argument (`R[:g(B)]`, or a default
            // `:$g = B` materialized by a pun) is a Pair: same key, and the
            // values compare like positional arguments.
            (ValueView::Pair(lk, lv), ValueView::Pair(rk, rv)) => {
                lk == rk
                    && self.parametric_arg_subtypes(
                        &lv.clone().deref_container(),
                        &rv.clone().deref_container(),
                    )
            }
            // The argument asked for decides (`$expected.ACCEPTS($actual)` in
            // rakudo), and `True` accepts anything.
            (_, ValueView::Bool(true)) => true,
            _ => lhs == rhs,
        }
    }

    /// Whether the type arguments `actual` of a parameterization of `base`
    /// satisfy the arguments `expected` another one names: the same types for
    /// the core classes, conforming ones for a role.
    // Cost: O(a * d), a = type arguments, d = depth of a type hierarchy.
    pub(in crate::runtime) fn parametric_args_conform(
        &self,
        base: &str,
        actual: &[Value],
        expected: &[Value],
    ) -> bool {
        let invariant = matches!(base, "Array" | "Hash" | "array");
        actual.len() == expected.len()
            && actual.iter().zip(expected).all(|(actual, expected)| {
                if invariant {
                    self.parametric_args_same(actual, expected)
                } else {
                    self.parametric_arg_subtypes(actual, expected)
                }
            })
    }

    /// [`Self::parametric_args_conform`] for arguments spelled in a type's name.
    /// `Associative` takes a key type too: any key when `expected` names none,
    /// `Any` when `actual` does not.
    // Cost: as `parametric_args_conform`, plus O(n) for the n chars spelled.
    pub(in crate::runtime) fn type_argument_names_conform(
        &self,
        base: &str,
        actual: &[&str],
        expected: &[&str],
    ) -> bool {
        let values = |names: &[&str]| -> Vec<Value> {
            names
                .iter()
                .map(|name| self.type_arg_value_from_name(name.trim()))
                .collect()
        };
        let (mut actual, expected) = (values(actual), values(expected));
        if base == "Associative" {
            // A hash's default type is no argument of its role.
            if expected.len() < actual.len() {
                actual.truncate(expected.len());
            } else if actual.len() < expected.len() {
                actual.push(Value::package(crate::symbol::wk::any()));
            }
        }
        self.parametric_args_conform(base, &actual, &expected)
    }

    /// Whether two type arguments are one type. A class is invariant in its
    /// arguments (`Array[Int] ~~ Array[Cool]` is `False`), where a role is
    /// covariant ([`Self::parametric_arg_subtypes`]).
    // Cost: O(a * d), a = nested type arguments, d = depth of a type hierarchy.
    pub(in crate::runtime) fn parametric_args_same(&self, lhs: &Value, rhs: &Value) -> bool {
        if let (ValueView::Package(l), ValueView::Package(r)) = (lhs.view(), rhs.view()) {
            // Everything conforms to `Any` and `Mu`, one to the other included.
            let universal = |name: Symbol| matches!(name.as_str(), "Any" | "Mu");
            if l == r || universal(l) || universal(r) {
                return l == r;
            }
        }
        if let (
            ValueView::ParametricRole {
                base_name: lb,
                type_args: la,
            },
            ValueView::ParametricRole {
                base_name: rb,
                type_args: ra,
            },
        ) = (lhs.view(), rhs.view())
        {
            return lb == rb
                && la.len() == ra.len()
                && la.iter().zip(ra.iter()).all(|(l, r)| self.parametric_args_same(l, r));
        }
        self.parametric_arg_subtypes(lhs, rhs) && self.parametric_arg_subtypes(rhs, lhs)
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn role_is_subtype(&self, lhs_role: &str, rhs_role: &str) -> bool {
        if lhs_role == rhs_role {
            return true;
        }
        let mut stack = vec![
            lhs_role
                .split_once('[')
                .map(|(base, _)| base)
                .unwrap_or(lhs_role)
                .to_string(),
        ];
        let mut seen = HashSet::new();
        while let Some(role) = stack.pop() {
            if !seen.insert(role.clone()) {
                continue;
            }
            for parent in self.registry().role_parents_of(&role) {
                // A parent may be recorded in parametric form ("P2[Int]");
                // compare and continue the walk on its base name.
                let parent_base = parent
                    .split_once('[')
                    .map(|(base, _)| base)
                    .unwrap_or(parent.as_str());
                if parent_base == rhs_role {
                    return true;
                }
                stack.push(parent_base.to_string());
            }
        }
        false
    }
}
