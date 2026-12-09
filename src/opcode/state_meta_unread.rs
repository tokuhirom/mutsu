//! Which `state` slots have no reader for their `__mutsu_state_key::<name>`
//! metadata entry, computed once when a chunk is finalized.
//!
//! `StateVarInit` publishes that entry into the env so a closure which captures
//! the state variable can find the variable's state-store key when it is
//! called (`vm_closure_dispatch`, the free-variable state sync). The entry is
//! looked up by the closure's free-variable NAME, so it has a reader only when
//! some closure names the variable. An anonymous state variable (a bare `$`,
//! `__ANON_STATE#<id>__`) has a name no source text can spell, so neither an
//! `EVAL` nor a runtime-compiled body can reach it; only a compiled closure
//! nested in this chunk that has it free (a thunk such as `($++ for ^3)`)
//! can. When none does, publishing the entry costs two env probes, and in a
//! fresh call scope an insert, on every execution for nothing (#7573).

use super::CompiledCode;
use crate::symbol::Symbol;

impl CompiledCode {
    /// Fill [`CompiledCode::state_meta_unread`]: `true` for an anonymous
    /// `state` slot whose metadata entry no closure can read. A chunk whose
    /// `stmt_pool` holds a body that runs by name keeps every entry, as does a
    /// named state variable (an `EVAL` may name it).
    // Cost: O(s * c * f), s = state slots of the chunk, c = closures compiled
    // in it, f = their free variables; once per chunk, at finalize.
    pub(super) fn compute_state_meta_unread(&mut self) {
        let mut unread = vec![false; self.locals.len()];
        if !self.state_locals.is_empty() && self.stmt_pool_only_compiled_closures() {
            for (slot, _) in &self.state_locals {
                let Some(name) = self.locals.get(*slot) else {
                    continue;
                };
                if !name.contains(crate::ast::ANON_SCALAR_PARAM) {
                    continue;
                }
                let sym = Symbol::intern(name);
                let captured = self
                    .closure_compiled_codes
                    .iter()
                    .any(|c| c.free_var_syms.contains(&sym));
                if let Some(flag) = unread.get_mut(*slot) {
                    *flag = !captured;
                }
            }
        }
        self.state_meta_unread = unread;
    }
}
