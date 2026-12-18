//! The unit's adoption of a package the parse composed when it closed it
//! (ADR-19959 §2.2).
//!
//! The parse-time compose compiled the package's methods on their own,
//! outside every scope of the unit: a method there resolves an operator or a
//! routine the enclosing block declares by name only, and misses it (a
//! block's `sub infix:«>»`, #20165). The unit's own compile compiled the same
//! methods in place, in the block's scope. Adopting the package, the unit
//! installs those bodies into the package's methods. The methods keep their
//! identity (the routine cells a slang's action worked on); only their code is
//! the unit's.

use super::*;

impl Interpreter {
    /// Replace the parse-composed role's method bodies with the unit's own
    /// compiled bodies, while retaining the role and method identities that a
    /// following BEGIN may already have observed.
    // Cost: O(d * c * m), d = declared methods, c = role candidates, m = methods per candidate.
    /// Give the role `role` (the one with `role_id`), which the program's
    /// parse registered, the deferred body the unit compiled in place
    /// (#20911): a composition at run time runs it over the unit's frame.
    // Cost: O(e + c * b), e = the scope's names, c = the role's candidates,
    // b = the body's statements.
    pub(crate) fn adopt_unit_compiled_role_body(
        &mut self,
        role: &str,
        role_id: u64,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) {
        // The names the body reaches that the composing scope lacks are
        // this scope's (`finish_role_registration`), not the parse's.
        let captured_env = self.env.flattened().capture_view();
        let adopt = |def: &mut crate::runtime::RoleDef| {
            def.deferred_body = deferred_body_ops.to_vec();
            def.captured_env = Some(captured_env.clone());
        };
        let mut registry = self.types.registry_mut();
        if let Some(def) = registry.roles.get_mut(role)
            && def.role_id == role_id
        {
            adopt(def);
        }
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == role_id {
                    adopt(&mut candidate.role_def);
                }
            }
        }
    }

    /// Install into the methods of `class`, a package the parse composed,
    /// the bodies the unit's compile compiled for its declaration
    /// (`method_decls`, keyed into `compiled_fns`). A method is matched by
    /// name and signature; one the unit compiled no body for keeps its own.
    /// Whether any body was installed.
    // Cost: O(d * m * t), d = the declaration's methods, m = the candidates of
    // a method name (one unless it is a `multi`), t = the candidates taken.
    pub(crate) fn adopt_unit_compiled_methods(
        &mut self,
        class: &str,
        method_decls: &[crate::opcode::CompiledMethodDecl],
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> bool {
        let compiled: Vec<(
            Symbol,
            bool,
            std::sync::Arc<crate::opcode::CompiledFunction>,
        )> = method_decls
            .iter()
            .filter(|decl| decl.name_expr.is_none())
            .filter_map(|decl| {
                let key = decl.compiled_routine_key?;
                Some((
                    decl.name,
                    decl.is_private,
                    std::sync::Arc::clone(compiled_fns.get(&key)?),
                ))
            })
            .collect();
        if compiled.is_empty() {
            return false;
        }
        let owner = Symbol::intern(class);
        let mut installed = false;
        // The readonly bindings of the scope the unit declares it in (a
        // loop's `-> $alias`), which a body there may not assign; the
        // parse-time compose saw none.
        let readonly = self.lexicals.capture_declaring_readonly_state();
        // The candidates already given a body, by name and index: a `multi`
        // may declare two candidates of one signature (one `is default`),
        // which take the unit's bodies in declaration order.
        let mut taken: Vec<(Symbol, usize)> = Vec::new();
        let mut registry = self.types.registry_mut();
        for (name, is_private, function) in &compiled {
            let Some(defs) = registry.user_methods_mut(owner, *name) else {
                continue;
            };
            // The candidate the composed declaration registered with this
            // signature (a `multi` has several), in the same namespace: a
            // private `!m` and a public `m` share the name.
            let signature = format!("{:?}", function.param_defs);
            let Some((index, def)) = defs.iter_mut().enumerate().find(|(index, def)| {
                def.role_origin.is_none()
                    && def.is_private == *is_private
                    && !taken.contains(&(*name, *index))
                    && signature == format!("{:?}", def.param_defs)
            }) else {
                continue;
            };
            taken.push((*name, index));
            def.compiled_code = Some(std::sync::Arc::clone(&function.code));
            def.compiled_fns = function.compiled_fns.clone();
            def.captured_readonly = Some(readonly.clone());
            installed = true;
        }
        installed
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn adopt_unit_compiled_role_methods(
        &mut self,
        role: &str,
        role_id: u64,
        role_index: usize,
        method_decls: &[crate::opcode::CompiledMethodDecl],
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> bool {
        let compiled: Vec<_> = method_decls
            .iter()
            .filter(|decl| decl.name_expr.is_none())
            .filter_map(|decl| {
                Some((
                    decl.name.as_str().to_string(),
                    decl.is_private,
                    std::sync::Arc::clone(compiled_fns.get(&decl.compiled_routine_key?)?),
                ))
            })
            .collect();
        let install = |role_def: &mut crate::runtime::RoleDef| {
            let mut taken = Vec::new();
            let mut installed = false;
            for (name, is_private, function) in &compiled {
                let Some(defs) = role_def.methods.get_mut(name) else {
                    continue;
                };
                let signature = format!("{:?}", function.param_defs);
                let Some((index, def)) = defs.iter_mut().enumerate().find(|(index, def)| {
                    def.role_origin.is_none()
                        && def.is_private == *is_private
                        && !taken.contains(&(name, *index))
                        && signature == format!("{:?}", def.param_defs)
                }) else {
                    continue;
                };
                taken.push((name, index));
                def.compiled_code = Some(std::sync::Arc::clone(&function.code));
                def.compiled_fns = function.compiled_fns.clone();
                installed = true;
            }
            installed
        };
        let mut registry = self.registry_mut();
        let mut installed = registry
            .roles
            .get_mut(role)
            .is_some_and(|def| def.role_id == role_id && install(def));
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == role_id {
                    installed |= install(&mut candidate.role_def);
                }
            }
            // The parse registered this candidate before the unit ran. If
            // the unit's other declarations register, restore the candidate's
            // written position. The unit may have hoisted later roles already,
            // so simply moving this one to the end loses source order.
            if let Some(index) = candidates
                .iter()
                .position(|candidate| candidate.role_def.role_id == role_id)
                && index != role_index
            {
                let candidate = candidates.remove(index);
                let position = role_index.min(candidates.len());
                candidates.insert(position, candidate);
            }
        }
        installed
    }
}
