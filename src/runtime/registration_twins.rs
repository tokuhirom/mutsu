//! Reuse a module mainline's hoisted multi candidate at its source position.
//!
//! A compiled mainline executes each sub declaration twice: once in its hoist
//! prologue and again in source order. A static multi candidate whose exact
//! registry entries survived the intervening statements needs no second
//! derivation. The source-order pass still performs its visibility, export and
//! lexical-capture bookkeeping in `exec_register_sub_op_in_registry`.

use super::*;

impl Interpreter {
    /// Scope candidate identities to this module-mainline execution. The
    /// previous identity belongs to a parent module suspended by a nested use.
    // Cost: O(1).
    pub(crate) fn begin_multi_twin_mainline(&mut self, code: &crate::opcode::CompiledCode) -> Option<usize> {
        self.dispatch
            .registered_multi_twin_code
            .replace(std::ptr::from_ref(code) as usize)
    }

    /// Drop identities that cannot outlive this mainline and resume its parent.
    // Cost: O(n), n = candidate sites recorded by this mainline.
    pub(crate) fn end_multi_twin_mainline(
        &mut self,
        code: &crate::opcode::CompiledCode,
        parent: Option<usize>,
    ) {
        let code_key = std::ptr::from_ref(code) as usize;
        self.dispatch
            .registered_multi_twins
            .retain(|(owner, _, _), _| *owner != code_key);
        self.dispatch.registered_multi_twin_code = parent;
    }

    /// Context in which the same candidate may be reused. An intervening
    /// lexical routine, import, redeclaration or rewritten unit must run the
    /// ordinary registration checks instead.
    // Cost: O(p), p = package-chain length.
    pub(crate) fn multi_twin_context_is_plain(&self, name: &str) -> bool {
        let package = self.current_package();
        self.module
            .module_load_stack
            .last()
            .is_some_and(|unit| unit == &package)
            && self.routine_stack.is_empty()
            && self.block_scope_depth == 0
            && self.env().get("__mutsu_in_eval").is_none_or(|flag| !flag.truthy())
            && self.dispatch.rewritten_unit_candidates.is_none()
            && self.env().get(&format!("&{name}")).is_none()
            && !self.imported_routine_alias_in_scope(name)
            && !self
                .routines()
                .functions
                .contains_key(&Symbol::intern(self.current_package_qualified(name)))
    }

    /// Remember every key installed by the hoisted pass, with its exact Arc.
    /// A missing key is not a reusable candidate.
    // Cost: O(k), k = keys installed by this candidate.
    pub(crate) fn record_multi_twin(
        &mut self,
        code: &crate::opcode::CompiledCode,
        fingerprint: u64,
        name: Symbol,
        keys: &[Symbol],
    ) {
        if keys.is_empty() {
            return;
        }
        let code_key = std::ptr::from_ref(code) as usize;
        if self.dispatch.registered_multi_twin_code != Some(code_key) {
            return;
        }
        let entries = {
            let routines = self.routines();
            keys.iter()
                .filter_map(|key| routines.functions.get(key).map(|def| (*key, def.clone())))
                .collect::<Vec<_>>()
        };
        if entries.len() == keys.len() {
            self.dispatch
                .registered_multi_twins
                .insert((code_key, fingerprint, name), entries);
        }
    }

    /// Consume the hoisted record only if every installed candidate remains
    /// the same object and its type names still resolve as they did then.
    /// This prevents a class or type alias declared between the two passes
    /// from silently retaining a candidate with the old constraint.
    // Cost: O(k + p), k = installed keys, p = signature parameters.
    pub(crate) fn take_multi_twin(
        &mut self,
        code: &crate::opcode::CompiledCode,
        fingerprint: u64,
        name: Symbol,
        params: &[crate::ast::ParamDef],
    ) -> Option<Vec<Symbol>> {
        let code_key = std::ptr::from_ref(code) as usize;
        if self.dispatch.registered_multi_twin_code != Some(code_key) {
            return None;
        }
        let Some(entries) = self
            .dispatch
            .registered_multi_twins
            .remove(&(code_key, fingerprint, name))
        else {
            return None;
        };
        let Some((_, first)) = entries.first() else {
            return None;
        };
        if first.param_defs.len() != params.len() {
            return None;
        }
        let package = self.current_package();
        for (written, installed) in params.iter().zip(&first.param_defs) {
            let now = written.type_constraint.as_ref().map(|name| {
                let name = name.replace("::?CLASS", &package);
                self.resolve_method_type_name(&package, &name)
            });
            if now != installed.type_constraint {
                return None;
            }
        }
        let routines = self.routines();
        entries
            .iter()
            .all(|(key, recorded)| {
                routines
                    .functions
                    .get(key)
                    .is_some_and(|current| Arc::ptr_eq(current, recorded))
            })
            .then(|| entries.iter().map(|(key, _)| *key).collect())
    }
}
