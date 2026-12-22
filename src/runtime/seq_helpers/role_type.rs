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
                // `R[Int:U]` are both `R[Int]`, but `R[Int]` is not `R[Int:D]`.
                if let (l_base, Some(_)) = crate::runtime::types::strip_type_smiley(&l_resolved)
                    && crate::runtime::types::strip_type_smiley(&r_resolved).1.is_none()
                {
                    return self
                        .parametric_arg_subtypes(&Value::package(Symbol::intern(l_base)), rhs);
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
                if lb != rb || la.len() != ra.len() {
                    return false;
                }
                la.iter()
                    .zip(ra.iter())
                    .all(|(l, r)| self.parametric_arg_subtypes(l, r))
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
            _ => lhs == rhs,
        }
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
    pub(in crate::runtime) fn role_is_subtype(&self, lhs_role: &str, rhs_role: &str) -> bool {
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
