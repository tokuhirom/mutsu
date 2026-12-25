//! Building a role through the metaobject protocol rather than a `role`
//! declaration: `Metamodel::ParametricRoleHOW.new_type(:name<R>)` followed by
//! `.^add_method`, `.^set_body_block` and `.^compose`, then consumed by
//! `.^mixin`/`does`/`but`. Tinky builds its per-workflow transition role
//! exactly this way.

use super::*;
use crate::value::ValueView;

impl Interpreter {



    /// Call the body block `set_body_block` installed on `role_name`, if any,
    /// with the consuming type as its only argument — Rakudo's
    /// `ParametricRoleHOW.specialize` runs `$!body_block(|@pos_args)` with the
    /// target type first. Only a MOP-built role has one; a declared role's
    /// body is its `deferred_body`, run by the composition sites themselves.
    // Cost: O(1) plus the block's own run time.
    pub(crate) fn run_role_body_block(
        &mut self,
        role_name: &str,
        target: Value,
    ) -> Result<(), RuntimeError> {
        let Some(block) = self.types.registry().role_body_blocks.get(role_name).cloned() else {
            return Ok(());
        };
        self.call_sub_value(block, vec![target])?;
        Ok(())
    }
}

impl crate::runtime::type_state::TypeState {
    /// Register an empty role named `name`, the type a
    /// `Metamodel::ParametricRoleHOW.new_type` call mints. Composition reads a
    /// role's methods and attributes from its `RoleDef`, so a MOP-built role
    /// needs one just like a declared role does.
    pub(super) fn register_metamodel_role(&mut self, name: &str) {
        if self.registry().roles.contains_key(name) {
            return;
        }
        let role_def = super::registration_class::builtin_role_def();
        self.registry_mut().roles.insert(name.to_string(), role_def.into());
    }

    /// `$role.^add_method($name, $code)` on a role: the candidates go to the
    /// role's own method table, which `does`/`but`/`.^mixin` copy into the
    /// consumer. A candidate of the other privacy already under the name
    /// survives, as for a class (mutsu keys public and private methods under
    /// one name). `role_id` names one declaration of a role group; without it
    /// the one that stands for the group takes the method.
    // Cost: O(c + k), c = the group's declarations, k = candidates already
    // registered under `method_name`.
    pub(crate) fn add_methods_to_role(
        &mut self,
        role_name: &str,
        role_id: Option<u64>,
        method_name: &str,
        private: bool,
        defs: Vec<MethodDef>,
    ) -> Result<Value, RuntimeError> {
        self.edit_role_definitions(role_name, role_id, |role| {
            let mut defs = defs.clone();
            if let Some(existing) = role.methods.get(method_name) {
                defs.extend(existing.iter().filter(|def| def.is_private != private).cloned());
            }
            role.methods.insert(method_name.to_string(), defs);
        });
        self.registry_mut().bump_method_generation();
        Ok(Value::NIL)
    }

    /// Run `edit` on every stored copy of a role definition: the group's own,
    /// and the candidate it is kept as. `role_id` names the declaration; the
    /// one that stands for the group without it.
    // Cost: O(c) edits at most, c = the group's declarations.
    pub(crate) fn edit_role_definitions(
        &mut self,
        role_name: &str,
        role_id: Option<u64>,
        mut edit: impl FnMut(&mut RoleDef),
    ) {
        let mut registry = self.registry_mut();
        let role_id = role_id.or_else(|| registry.roles.get(role_name).map(|role| role.role_id));
        if let Some(role) = registry.roles.get_mut(role_name)
            && role_id.is_none_or(|id| role.role_id == id)
        {
            edit(role);
        }
        if let Some(id) = role_id
            && let Some(candidates) = registry.role_candidates.get_mut(role_name)
        {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == id {
                    edit(&mut candidate.role_def);
                }
            }
        }
    }

    /// Whether `[role, parent]` names a role declaration and a role or class
    /// it was declared with (`does P`, `is C`): what the native `add_role` and
    /// `add_parent` a role HOW's override defers to have nothing left to do for.
    // Cost: O(c + p), c = the group's declarations, p = the role's parents.
    pub(crate) fn role_already_has_parent(&self, args: &[Value]) -> bool {
        let Some((group, _)) = args.first().and_then(|t| self.role_declaration_target(t)) else {
            return false;
        };
        let Some(parent) = args.get(1) else {
            return false;
        };
        let parent = super::registration_class::type_value_name(
            &self.normalize_role_type_object(parent),
        );
        self.registry()
            .role_parents
            .get(&group)
            .is_some_and(|parents| parents.contains(&parent))
    }

    /// The role declaration a type object names, as `(group, role_id)`: the
    /// candidate-keyed type object a role HOW's methods receive, or an entry
    /// of `.^candidates`. `None` for a role group, a class and everything else.
    // Cost: O(c), c = the group's declarations.
    pub(crate) fn role_declaration_target(&self, target: &Value) -> Option<(String, u64)> {
        match target.view() {
            ValueView::Package(name) => self.role_candidate_group(name.as_str()),
            ValueView::Instance { attributes, .. } => {
                let attributes = attributes.as_map();
                let ValueView::Int(index) = attributes
                    .get(crate::sym!("__mutsu_role_candidate_idx"))?
                    .view()
                else {
                    return None;
                };
                let group = attributes
                    .get(crate::sym!("__mutsu_role_base_name"))?
                    .to_string_value();
                let role_id = self
                    .registry()
                    .role_candidates
                    .get(&group)?
                    .get(usize::try_from(index).ok()?)?
                    .role_def
                    .role_id;
                Some((group, role_id))
            }
            _ => None,
        }
    }

    /// `$role.^set_body_block(&block)`: remember the block every composition
    /// of the role calls (see [`Interpreter::run_role_body_block`]).
    // Cost: O(1).
    pub(crate) fn set_role_body_block(&mut self, role_name: &str, block: Value) -> Value {
        self.registry_mut()
            .role_body_blocks
            .insert(role_name.to_string(), block);
        Value::NIL
    }
}
