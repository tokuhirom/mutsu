//! The metaobject protocol of a role declared through a role-kind declarator
//! (`EXPORTHOW::DECLARE`, or a slang's `package_declarator` whose `$*PKGDECL`
//! is `role`): the HOW's own `new_type`, `add_role`, `add_parent`,
//! `add_attribute` and `add_method` family run for what the declaration
//! registered, as `declare_drive_how_protocol` does for a class (ADR-0091).

use super::*;

impl Interpreter {
    /// Hand each part of the just-registered role declaration `role_id` of
    /// `group` to the HOW's override of the method that adds it, in rakudo's
    /// order. `candidate` is the declaration's own type object. The native
    /// method an override defers to (`callsame`) finds the part installed.
    // Cost: O(1) registry probes per overridable method, plus one call per
    // declared part the HOW overrides the adder of.
    pub(crate) fn declare_drive_role_how_protocol(
        &mut self,
        how: &Value,
        candidate: &str,
        group: &str,
        role_id: u64,
        method_decls: &[crate::opcode::CompiledMethodDecl],
    ) -> Result<(), RuntimeError> {
        let type_obj = Value::package(Symbol::intern(candidate));
        if self.types.declare_how_has_user_method(how, "new_type") {
            self.types.pending_declare_new_type = Some(type_obj.clone());
            let name = Value::str(crate::value::user_facing_type_name(group).into_owned());
            let result = self.call_method_with_values(
                how.clone(),
                "new_type",
                vec![Value::pair("name".to_string(), name)],
            );
            self.types.pending_declare_new_type = None;
            result?;
        }
        let parents = self
            .types
            .registry()
            .role_parents
            .get(group)
            .cloned()
            .unwrap_or_default();
        for parent in parents {
            let adder = if self.types.is_role(super::class::role_base_name(&parent)) {
                "add_role"
            } else {
                "add_parent"
            };
            if self.types.declare_how_has_user_method(how, adder) {
                let parent = Value::package(Symbol::intern(&parent));
                self.call_method_with_values(how.clone(), adder, vec![type_obj.clone(), parent])?;
            }
        }
        if self.types.declare_how_has_user_method(how, "add_attribute") {
            let index = self
                .types
                .registry()
                .role_candidates
                .get(group)
                .and_then(|all| all.iter().position(|c| c.role_def.role_id == role_id));
            for attribute in self.role_candidate_own_attribute_objects(group, index) {
                self.call_method_with_values(
                    how.clone(),
                    "add_attribute",
                    vec![type_obj.clone(), attribute],
                )?;
            }
        }
        self.drive_role_how_methods(how, &type_obj, group, role_id, method_decls)
    }

    /// The `add_method` / `add_multi_method` / `add_private_method` /
    /// `add_meta_method` half of [`Self::declare_drive_role_how_protocol`], in
    /// the methods' written order.
    // Cost: O(m), m = the declared methods, plus the overrides' own cost.
    fn drive_role_how_methods(
        &mut self,
        how: &Value,
        type_obj: &Value,
        group: &str,
        role_id: u64,
        method_decls: &[crate::opcode::CompiledMethodDecl],
    ) -> Result<(), RuntimeError> {
        let mut multis_seen: HashMap<Symbol, usize> = HashMap::new();
        for decl in method_decls.iter().filter(|decl| decl.name_expr.is_none()) {
            let name = decl.name.as_str();
            let nth_multi = if decl.multi {
                let seen = multis_seen.entry(decl.name).or_default();
                *seen += 1;
                *seen - 1
            } else {
                0
            };
            let adder = match name.strip_prefix('^') {
                Some(_) => "add_meta_method",
                None if decl.is_private => "add_private_method",
                None if decl.multi => "add_multi_method",
                None => "add_method",
            };
            if !self.types.declare_how_has_user_method(how, adder) {
                continue;
            }
            let Some(def) = self.types.role_declared_method(
                group,
                role_id,
                name,
                decl.is_private,
                nth_multi,
            ) else {
                continue;
            };
            let method = self.make_method_object_with_owner(
                name,
                &def,
                false,
                def.return_type.clone(),
                Some(std::slice::from_ref(&def)),
                Some(group),
            );
            let added = Value::str(name.trim_start_matches(['^', '!']).to_string());
            self.call_method_with_values(
                how.clone(),
                adder,
                vec![type_obj.clone(), added, method],
            )?;
        }
        Ok(())
    }
}

impl crate::runtime::type_state::TypeState {
    /// The identity (id, position among the group's declarations) of the role
    /// the declaration site `decl_id` registered as `group` and its
    /// declarator's HOW built, while that role is still registered.
    // Cost: O(c), c = the group's declarations; one probe for other sites.
    pub(crate) fn how_built_role(&self, decl_id: u64, group: &str) -> Option<(u64, usize)> {
        let registry = self.registry();
        let role_id = *registry.how_built_roles.get(&decl_id)?;
        let position = registry
            .role_candidates
            .get(group)
            .and_then(|all| all.iter().position(|c| c.role_def.role_id == role_id));
        let is_group = registry
            .roles
            .get(group)
            .is_some_and(|role| role.role_id == role_id);
        (position.is_some() || is_group).then(|| (role_id, position.unwrap_or(0)))
    }

    /// The `nth` method called `name` the role declaration `role_id` itself
    /// declares (not one a `does` parent brought).
    // Cost: O(c + k), c = the group's declarations, k = methods of the name.
    fn role_declared_method(
        &self,
        group: &str,
        role_id: u64,
        name: &str,
        private: bool,
        nth: usize,
    ) -> Option<MethodDef> {
        let registry = self.registry();
        let definition = registry
            .roles
            .get(group)
            .map(|role| &**role)
            .filter(|role| role.role_id == role_id)
            .or_else(|| {
                registry
                    .role_candidates
                    .get(group)?
                    .iter()
                    .map(|candidate| &candidate.role_def)
                    .find(|role| role.role_id == role_id)
            })?;
        definition
            .methods
            .get(name)?
            .iter()
            .filter(|def| def.role_origin.is_none() && def.is_private == private)
            .nth(nth)
            .cloned()
    }
}
