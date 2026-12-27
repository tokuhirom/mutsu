//! `Metamodel::ParametricRoleHOW` member introspection: what `.^methods` and
//! `.^attributes` report for a role type object, and the attributes a
//! run-time mixin (`$o but R`, `$o does R`) contributes to `.^attributes`.

use super::*;
use crate::value::ValueView;

impl Interpreter {


    /// `R.^methods`: the methods the role itself declares. Rakudo generates a
    /// public attribute's accessor only when a class composes the role, and a
    /// role's `does`/`also does` parents keep their own methods (each is
    /// listed by `R.^roles[N].^methods`), so neither appears here. A
    /// `submethod` does (`(m BUILD)`).
    // Cost: O(m), m = methods the role (with its composed parents) holds.
    pub(super) fn role_own_method_objects(
        &self,
        role_name: &str,
        candidate: Option<usize>,
        include_private: bool,
    ) -> Vec<Value> {
        let role_name = self.types.role_group_name(role_name);
        let role_name = role_name.as_str();
        let mut result = Vec::new();
        let registry = self.types.registry();
        let role_def = candidate
            .and_then(|idx| registry.role_candidates.get(role_name)?.get(idx))
            .map(|cand| &cand.role_def)
            .or_else(|| {
                let declaring = &registry.roles_in_trait_dispatch;
                let (_, so_far) = declaring.iter().rev().find(|(role, _)| role == role_name)?;
                Some(&**so_far)
            })
            .or_else(|| registry.roles.get(role_name).map(|r| &**r));
        let Some(role_def) = role_def else {
            return result;
        };
        for (method_name, overloads) in role_def.methods.iter() {
            let own: Vec<MethodDef> = overloads
                .iter()
                .filter(|m| m.role_origin.as_deref().is_none_or(|origin| origin == role_name))
                .cloned()
                .collect();
            let Some(first) = own.first() else {
                continue;
            };
            if first.is_private && !include_private {
                continue;
            }
            result.push(self.make_method_object_with_owner(
                method_name,
                first,
                own.len() > 1,
                first.return_type.clone(),
                Some(&own),
                Some(role_name),
            ));
        }
        result
    }

    /// Answers `ask`, a question about the methods of the type `args` begins
    /// with, as if the method whose traits are running were not declared yet:
    /// Rakudo adds a method to its class once its traits have run.
    // Cost: O(1) besides `ask`; O(m) while a trait runs, m = candidates of the
    // method.
    pub(crate) fn without_method_in_traits<T>(
        &mut self,
        args: &[Value],
        ask: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let running = self.types.registry().methods_in_trait_dispatch.last().copied();
        let hidden = running.zip(args.first()).and_then(|((owner, name, idx), receiver)| {
            if owner.as_str() != self.mop_receiver_owner(receiver) {
                return None;
            }
            let all = self.types.registry().user_method_overloads_sym(owner, name)?;
            Some((owner, name, all.get(..idx)?.to_vec(), all.to_vec()))
        });
        let Some((owner, name, earlier, all)) = hidden else {
            return ask(self);
        };
        self.types.registry_mut().set_user_methods(owner, name, earlier);
        let answer = ask(self);
        self.types.registry_mut().set_user_methods(owner, name, all);
        answer
    }

    /// The method table of the role type object `receiver` names, `None` for
    /// anything else: the role's own methods by name, without its submethods.
    // Cost: O(m), m = methods the role (with its composed parents) holds.
    pub(super) fn role_method_table(&self, receiver: &Value, owner: &str) -> Option<ValueMap> {
        let candidate = self.types.role_candidate_receiver(receiver, owner)?;
        let mut table = ValueMap::default();
        for method in self.role_own_method_objects(owner, candidate, false) {
            let ValueView::Instance { class_name, attributes, .. } = method.view() else {
                continue;
            };
            if class_name == crate::sym!("Submethod") {
                continue;
            }
            let Some(name) = attributes.as_map().get("name").map(Value::to_string_value) else {
                continue;
            };
            table.insert(name, method.clone());
        }
        Some(table)
    }

    /// `R.^attributes`: the attributes declared in the role's own body. Those
    /// of a `does`/`also does` parent are copied into the role's definition
    /// for composition, but Rakudo reports them only on the parent. For the
    /// candidate `candidate` of the role group `role_name` (an index into
    /// `.^candidates`, which carries it as `__mutsu_role_candidate_idx`), or
    /// for the role registered under the name when `None` or out of range.
    // Cost: O(a), a = attributes the candidate (with its composed parents) holds.
    pub(super) fn role_candidate_own_attribute_objects(
        &self,
        role_name: &str,
        candidate: Option<usize>,
    ) -> Vec<Value> {
        let role_name = self.types.role_group_name(role_name);
        let role_name = role_name.as_str();
        let registry = self.types.registry();
        let role_def = candidate
            .and_then(|idx| registry.role_candidates.get(role_name)?.get(idx))
            .map(|cand| &cand.role_def)
            .or_else(|| registry.roles.get(role_name).map(|r| &**r));
        let Some(role_def) = role_def else {
            return Vec::new();
        };
        let own: Vec<_> = role_def
            .attributes
            .iter()
            .filter(|attr| role_def.own_attribute_names.contains(&attr.name))
            .cloned()
            .collect();
        own.iter()
            .map(|attr| self.make_attribute_object(attr, role_name))
            .collect()
    }

    /// The attributes the roles mixed into `receiver` at run time contribute,
    /// most recently applied role first, each role's own before its parents'
    /// (`(5 but R).^attributes` is `($!x $!value)` in Rakudo: the mixin's
    /// anonymous class sits ahead of the base type). Empty for a non-mixin.
    // Cost: O(r * a), r = mixed-in roles, a = attributes per role.
    pub(super) fn mixin_role_attribute_objects(&self, receiver: &Value, base: &str) -> Vec<Value> {
        if !matches!(receiver.view(), ValueView::Mixin(..)) {
            return Vec::new();
        }
        // A role mixed in again is a layer of its own (#20004), outermost
        // first.
        let (_, layers) = crate::value::peel_mixins(receiver);
        layers
            .iter()
            .rev()
            .flat_map(|mixins| crate::value::types::mixin_role_keys_applied_last_first(mixins, base))
            .collect::<Vec<_>>()
            .iter()
            .flat_map(|role| {
                let registry = self.types.registry();
                let Some(role_def) = registry.roles.get(role.as_str()) else {
                    return Vec::new();
                };
                let (mut own, inherited): (Vec<_>, Vec<_>) = role_def
                    .attributes
                    .iter()
                    .partition(|attr| role_def.own_attribute_names.contains(&attr.name));
                own.extend(inherited);
                own.into_iter()
                    .map(|attr| {
                        self.with_mixin_attribute_package(
                            self.make_attribute_object(attr, role),
                            receiver,
                            base,
                        )
                    })
                    .collect::<Vec<_>>()
            })
            .collect()
    }

    /// `attribute` with `.package` answering the mixin's anonymous class
    /// (`Int+{R}`, the type name the mixed value reports), as rakudo's does for
    /// an attribute a role contributes to a run-time mixin.
    // Cost: O(r), r = roles composed into the value (the name build).
    fn with_mixin_attribute_package(&self, attribute: Value, receiver: &Value, base: &str) -> Value {
        let name = crate::value::types::what_type_name(receiver);
        if name == base {
            return attribute;
        }
        match attribute.view() {
            ValueView::Instance {
                class_name,
                attributes,
                ..
            } => {
                let mut map = attributes.as_map().clone();
                map.insert("__mutsu_attr_package".to_string(), Value::str(name));
                Value::make_instance(class_name, map)
            }
            _ => attribute,
        }
    }
}

impl crate::runtime::type_state::TypeState {
    /// The role a `.^` receiver names, when it is a role type object (not a
    /// class, which also answers for its punned role's name once punned).
    // Cost: O(1), two registry probes.
    pub(super) fn mop_receiver_role(&self, receiver: &Value, owner: &str) -> Option<String> {
        if !matches!(receiver.view(), ValueView::Package(_)) {
            return None;
        }
        let registry = self.registry();
        (registry.roles.contains_key(owner) && !registry.classes.contains_key(owner))
            .then(|| owner.to_string())
    }

    /// Whether `receiver` (owned by `owner`) is a role type object or one
    /// candidate of a role group, as `.^candidates` hands it out: `Some` with
    /// the candidate's index when it is one, `Some(None)` for the role
    /// itself, `None` for anything else (a class, an instance).
    // Cost: O(1), a few registry probes.
    pub(super) fn role_candidate_receiver(
        &self,
        receiver: &Value,
        owner: &str,
    ) -> Option<Option<usize>> {
        if let ValueView::Instance { attributes, .. } = receiver.view()
            && let Some(idx) = attributes.as_map().get(crate::sym!("__mutsu_role_candidate_idx"))
            && self.registry().role_candidates.contains_key(owner)
        {
            return Some(match idx.view() {
                ValueView::Int(i) => usize::try_from(i).ok(),
                _ => None,
            });
        }
        // An individual role the expression `role { ... }` evaluates to is the
        // type object of its candidate site key (`R\0<id>`), not of the group
        // the registry holds it under: the candidate is the declaration whose
        // id the key carries, `None` when it is the group's own definition.
        if matches!(receiver.view(), ValueView::Package(_))
            && let Some((group, role_id)) = self.role_candidate_group(owner)
        {
            return Some(
                self.registry()
                    .role_candidates
                    .get(&group)
                    .and_then(|cands| cands.iter().position(|c| c.role_def.role_id == role_id)),
            );
        }
        self.mop_receiver_role(receiver, owner).map(|_| None)
    }
}
