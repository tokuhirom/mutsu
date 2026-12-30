//! `enum Foo does Role (...)` — role composition on an enum declaration.
//!
//! Rakudo's `enum` accepts the same `does` trait a class does: the role's
//! methods become methods of the enum's type object and of every enum value,
//! and the enum type-checks as doing the role. mutsu records the composition in
//! the same `class_composed_roles` registry a class uses (an enum has no
//! `ClassDef`, but role membership is keyed by type *name*, so the store is
//! shared), and dispatches the role's methods for an `Enum` / enum-`Package`
//! receiver from here.

use super::*;

impl Interpreter {
    /// Record the roles a `enum X does R` declaration composes. Transitive role
    /// parents are included, so `R2 does R1` makes the enum do `R1` too.
    pub(crate) fn compose_roles_onto_enum(
        &mut self,
        enum_type_name: &str,
        roles: &[String],
    ) -> Result<(), RuntimeError> {
        if roles.is_empty() {
            return Ok(());
        }
        let mut direct = Vec::new();
        let mut composed = Vec::new();
        for role in roles {
            let resolved = self.resolve_declared_type_name(role);
            let base = resolved
                .split_once('[')
                .map_or(resolved.as_str(), |(base, _)| base)
                .to_string();
            // The setting's `Real` and `Numeric` have `pred` and `succ` of their
            // own, as `Enumeration`, the role of every enum, does.
            if matches!(base.as_str(), "Real" | "Numeric") {
                return Err(RuntimeError::new(format!(
                    "Method 'pred' must be resolved by class {enum_type_name} because it exists \
                     in multiple roles (Enumeration, {base})"
                )));
            }
            if !self.types.has_role(&base) && !crate::compile_shared::is_builtin_role_name(&base) {
                return Err(if self.has_type(&base) || self.is_resolvable_type(&base) {
                    super::registration_class_parents::not_composable_error(&base, enum_type_name)
                } else {
                    self.types.unknown_role_error(role)
                });
            }
            direct.push(resolved.clone());
            // Walk role parents so an enum doing `R2` (which does `R1`) also
            // type-checks as doing `R1`, matching class composition.
            let mut stack = vec![base];
            let mut seen = std::collections::HashSet::new();
            while let Some(name) = stack.pop() {
                if !seen.insert(name.clone()) {
                    continue;
                }
                if !composed.contains(&name) {
                    composed.push(name.clone());
                }
                if let Some(parents) = self.types.registry().role_parents.get(&name) {
                    for parent in parents.clone() {
                        let parent_base = parent
                            .split_once('[')
                            .map_or(parent.as_str(), |(base, _)| base)
                            .to_string();
                        stack.push(parent_base);
                    }
                }
            }
        }
        let mut registry = self.types.registry_mut();
        registry
            .class_composed_roles
            .insert(enum_type_name.to_string(), composed);
        registry
            .class_direct_composed_roles
            .insert(enum_type_name.to_string(), direct);
        Ok(())
    }



    /// Run a composed role's method for an enum receiver (`red.greet`,
    /// `Col.greet`, `A.ACCEPTS(5)`). `None` means no composed role supplies it,
    /// so the caller keeps its own dispatch.
    pub(crate) fn dispatch_enum_role_method(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let enum_name = self.types.enum_receiver_with_roles(target)?;
        let roles = self
            .types.registry()
            .class_composed_roles
            .get(&enum_name)
            .cloned()
            .unwrap_or_default();
        for role_name in roles {
            let Some(overloads) = self
                .types.registry()
                .roles
                .get(&role_name)
                .and_then(|role| role.methods.get(method))
                .cloned()
            else {
                continue;
            };
            for def in overloads {
                let matched = match self.candidate_args_match(&def, args) {
                    Ok(matched) => matched,
                    Err(e) => return Some(Err(e)),
                };
                if def.is_private || !matched {
                    continue;
                }
                let result = self.run_resolved_method_compiled_or_treewalk(
                    &role_name,
                    &role_name,
                    method,
                    def,
                    AttrMap::new(),
                    args.to_vec(),
                    Some(target.clone()),
                );
                return Some(result.map(|(value, _)| value));
            }
        }
        None
    }
}

impl crate::runtime::type_state::TypeState {
    /// The enum type name a receiver stands for, when that enum composes roles.
    fn enum_receiver_with_roles(&self, target: &Value) -> Option<String> {
        let name = match target.view() {
            ValueView::Enum { enum_type, .. } => enum_type.as_str(),
            ValueView::Package(name) => name.as_str(),
            _ => return None,
        };
        if !self.registry().enum_types.contains_key(name) {
            return None;
        }
        let has_roles = self
            .registry()
            .class_composed_roles
            .get(name)
            .is_some_and(|roles| !roles.is_empty());
        has_roles.then(|| name.to_string())
    }

    /// Whether the enum `member` belongs to composes a role of its own.
    // Cost: O(1), two registry lookups.
    pub(crate) fn enum_composes_roles(&self, member: &Value) -> bool {
        self.enum_receiver_with_roles(member).is_some()
    }

    /// Does the enum this receiver belongs to compose a role supplying
    /// `method`? Cheap registry lookup, no dispatch — used to decide whether
    /// the smartmatch `ACCEPTS` protocol applies to an enum matcher.
    pub(crate) fn enum_composes_role_method(&self, target: &Value, method: &str) -> bool {
        let Some(enum_name) = self.enum_receiver_with_roles(target) else {
            return false;
        };
        self.registry()
            .class_composed_roles
            .get(&enum_name)
            .is_some_and(|roles| {
                roles
                    .iter()
                    .any(|role| self.role_or_parent_has_method(role, method))
            })
    }
}
