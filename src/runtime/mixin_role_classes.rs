//! The classes a value gets from the roles mixed into it: `5 but R` with
//! `role R is Q` is a `Q` too.
//!
//! Rakudo linearizes the mixin type like any class, so `Q` stands behind the
//! value's own classes and before `Any` (`Int+{R}, Int, Cool, Q, Any, Mu`).
//! A mixin around an instance has a class of its own that inherits `Q`; the
//! answers here are for the mixins around any other value, which have none.
use super::methods_mixin_dispatch::mixin_roles_newest_first;
use super::*;
use crate::symbol::Symbol;
use crate::value::MixinOverrides;

impl crate::runtime::type_state::TypeState {
    /// The classes the roles of `mixins` inherit from, each followed by its own
    /// ancestors below `Any`.
    // Cost: O(r + c), r = roles reachable from the mixed-in ones, c = classes
    // in the linearizations of their parents.
    pub(crate) fn mixin_role_classes(&mut self, mixins: &MixinOverrides) -> Vec<Symbol> {
        let mut pending = mixin_roles_newest_first(mixins);
        pending.reverse();
        let mut seen: std::collections::HashSet<String> = pending.iter().cloned().collect();
        let mut classes: Vec<Symbol> = Vec::new();
        while let Some(role) = pending.pop() {
            for parent in self.registry().role_parents_of(&role) {
                let (is_role, is_class) = {
                    let registry = self.registry();
                    let base = parent.split('[').next().unwrap_or(&parent);
                    (
                        registry.roles.contains_key(base),
                        registry.classes.contains_key(&parent),
                    )
                };
                if is_role {
                    if seen.insert(parent.clone()) {
                        pending.push(parent);
                    }
                } else if is_class {
                    for class in self.class_mro(&parent).iter() {
                        if !matches!(class.as_str(), "Cool" | "Any" | "Mu")
                            && !classes.contains(class)
                        {
                            classes.push(*class);
                        }
                    }
                }
            }
        }
        classes
    }
}

impl crate::runtime::type_state::TypeState {
    /// Makes `$?CLASS` in `def`, a method of `role` called as `self.Role::m`,
    /// the class in the MRO of `receiver_class` that does the role, as it is
    /// for the method the role gave that class.
    // Cost: O(m * r), m = MRO length, r = roles a class does; O(1) when `role`
    // is no role.
    pub(super) fn bind_composing_class(
        &mut self,
        receiver_class: Symbol,
        role: Symbol,
        def: &mut MethodDef,
    ) {
        if !self.registry().roles.contains_key(role.as_str()) {
            return;
        }
        let mro = self.class_mro(receiver_class.as_str());
        let composer = {
            let registry = self.registry();
            mro.iter().copied().find(|class| {
                registry.class_composed_roles.get(class.as_str()).is_some_and(|roles| {
                    roles.iter().any(|done| done.split('[').next() == Some(role.as_str()))
                })
            })
        };
        if let Some(composer) = composer {
            let mut bindings = def.role_param_bindings.as_deref().cloned().unwrap_or_default();
            bindings.retain(|(name, _)| name != "?CLASS");
            bindings.push(("?CLASS".to_string(), Value::package(composer)));
            def.role_param_bindings = Some(std::sync::Arc::new(bindings));
        }
    }
}

impl Interpreter {
    /// [`mixin_role_classes`](crate::runtime::type_state::TypeState::mixin_role_classes) of `target`, when it is a mixin around
    /// a value that is no instance of a class.
    // Cost: O(1) for any other value, else as `mixin_role_classes`.
    pub(crate) fn classes_from_mixed_in_roles(&mut self, target: &Value) -> Vec<Symbol> {
        match target.view() {
            ValueView::Mixin(inner, mixins)
                if !matches!(inner.view(), ValueView::Instance { .. }) =>
            {
                self.types.mixin_role_classes(mixins)
            }
            _ => Vec::new(),
        }
    }

    /// The class a mixed-in role inherits from that answers `method` for the
    /// mixin `target`: no class of the value itself but `Any` and `Mu` has it.
    // Cost: O(c + m), c = classes from the roles, m = the value's own MRO.
    pub(super) fn mixed_in_class_answering(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Symbol> {
        let classes = self.classes_from_mixed_in_roles(target);
        if classes.is_empty() || method.starts_with(['!', '^']) {
            return None;
        }
        let answering = classes
            .into_iter()
            .find(|class| self.has_user_method(class.as_str(), method))?;
        let ValueView::Mixin(inner, _) = target.view() else {
            return None;
        };
        let own = self.dispatch_mro(inner);
        let own_answers = own
            .iter()
            .filter(|class| !matches!(class.as_str(), "Any" | "Mu"))
            .any(|class| {
                crate::builtins::builtin_type_methods::builtin_level_declares(
                    class.as_str(),
                    method,
                ) || self.types.registry().user_method_overloads(class.as_str(), method).is_some()
            });
        (!own_answers).then_some(answering)
    }

    /// Adds to `found`, the `.can` answers of the mixin `target`, the methods of
    /// the class [`Self::mixed_in_class_answering`] finds.
    // Cost: O(c), c = candidates of the method along the class's MRO.
    pub(super) fn methods_of_mixed_in_class(
        &mut self,
        target: &Value,
        method: &str,
        found: &mut Vec<Value>,
    ) {
        if let Some(class) = self.mixed_in_class_answering(target, method) {
            found.extend(self.collect_can_methods(&Value::package(class), method));
        }
    }

    /// Runs `method` of `class`, which a role mixed into `target` inherits
    /// from, with the mixin as the invocant.
    // Cost: O(c), c = candidates of the method, plus the call.
    pub(super) fn call_method_of_mixed_in_class(
        &mut self,
        target: &Value,
        class: Symbol,
        method: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        let resolved =
            self.resolve_method_with_owner_invocant(class.as_str(), method, &args, target)?;
        let Some((owner, def)) = resolved else {
            return self.user_multi_no_match(class.as_str(), method, args, target.clone(), None);
        };
        self.run_method_of_mro_level(
            class.as_str(),
            (owner, def),
            method,
            crate::value::AttrMap::default(),
            args,
            target.clone(),
        )
        .map(|(result, _)| result)
    }

    /// `self!name()` in a method of a class that the mixin `target` got from
    /// a role. `None` when the caller is no such class or has no such method.
    // Cost: O(c) for another caller, c = classes from the roles; otherwise the
    // private lookup and the call.
    pub(super) fn call_private_method_of_mixed_in_class(
        &mut self,
        target: &Value,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let classes = self.classes_from_mixed_in_roles(target);
        if classes.is_empty() {
            return None;
        }
        let caller = self.private_calling_package()?;
        if !classes.iter().any(|class| class.as_str() == caller) {
            return None;
        }
        match self.resolve_private_method_any_owner(&caller, name, args) {
            Ok(found) => {
                let (owner, def) = found.filter(|(owner, _)| *owner == caller)?;
                let result = self.run_resolved_method_compiled_or_treewalk(
                    &caller,
                    &owner,
                    name,
                    def,
                    crate::value::AttrMap::default(),
                    args.to_vec(),
                    Some(target.clone()),
                );
                Some(result.map(|(result, _)| result))
            }
            Err(err) => Some(Err(err)),
        }
    }

    /// The candidates of `method` that [`Self::mixed_in_class_answering`]
    /// finds, for a role's method of the mixin `target` to defer to.
    // Cost: O(c), c = candidates in the deferral expansion.
    pub(super) fn mixed_in_class_deferral(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Vec<DeferralEntry>, RuntimeError> {
        let Some(class) = self.mixed_in_class_answering(target, method) else {
            return Ok(Vec::new());
        };
        let (ranked, _) =
            self.matched_deferral_candidates(class.as_str(), method, args, target, None)?;
        let candidates = ranked
            .into_iter()
            .map(|(owner, def)| DeferralEntry::Candidate {
                owner,
                def,
                wraps_spliced: false,
                unmatched: false,
            })
            .collect();
        Ok(self.put_candidates_behind_protos(None, method, candidates))
    }

    /// The `FALLBACK` a mixed-in role or its class gives the mixin `target`,
    /// asked for `method` when the value itself has none. `None` when there is
    /// no `FALLBACK`.
    // Cost: O(r + c) for a mixin without one, r = roles, c = their classes;
    // otherwise the calls.
    pub(super) fn try_mixin_fallback(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        const FALLBACK: &str = "FALLBACK";
        let ValueView::Mixin(inner, mixins) = target.view() else {
            return None;
        };
        if method == FALLBACK
            || method.starts_with(['!', '^'])
            || matches!(inner.view(), ValueView::Instance { .. })
        {
            return None;
        }
        let roles = mixin_roles_newest_first(mixins);
        if !self.mixin_role_answers(mixins, &roles, FALLBACK)
            && self.mixed_in_class_answering(target, FALLBACK).is_none()
        {
            return None;
        }
        match self.call_method_with_values((**inner).clone(), method, args.to_vec()) {
            Err(e) if e.is_method_not_found_for(method) => {}
            answered => return Some(answered),
        }
        let mut fallback_args = vec![Value::str(method.to_string())];
        fallback_args.extend_from_slice(args);
        Some(self.call_method_with_values(target.clone(), FALLBACK, fallback_args))
    }
}

/// Whether a type object answers `method` itself, so that no `FALLBACK` is
/// asked for it: a private or metaobject call, or a method of `Any` or `Mu`.
// Cost: O(n), n = bytes of the name.
pub(super) fn object_answers(method: &str) -> bool {
    method.starts_with(['!', '^'])
        || ["Any", "Mu"].iter().any(|level| {
            crate::builtins::builtin_type_methods::builtin_level_declares(level, method)
        })
}
