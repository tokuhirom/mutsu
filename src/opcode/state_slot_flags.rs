//! What `StateVarInit` may leave out of the env for each `state` slot, computed
//! once when a chunk is finalized (#7573).
//!
//! On every execution `StateVarInit` used to mirror the variable into the env
//! and publish its `__mutsu_state_key::<name>` metadata entry. In a routine's
//! fresh call scope that cost two env probes that walk the chain to a miss and
//! an insert that allocated the scope's table, dropped again on return, even
//! when nothing ever reads either by name.
//!
//! - **The variable** (`state_env_free`). The slot and the state store share
//!   one cell, so the env copy matters only to a by-name reader. A slot is
//!   env-free under exactly the static conditions the env-free declaration
//!   lane uses for a `my` (`vm_decl_lane::env_free_scalar_bind_static`): no
//!   name-based reader (`needs_env_sync`), no shadowing slot of the same name,
//!   no reflective access in the chunk (`EVAL`, `::($name)`, pseudo-packages),
//!   and no `stmt_pool` body that runs by name against the env. The name must
//!   also be an ordinary lexical: a dynamic (`state $*d`) is read by name from
//!   callees, a `state &f` is resolved by name when `f()` is called, and a
//!   special variable (`$_`, `$/`) has readers of its own.
//! - **The metadata entry** (`state_meta_unread`). It is read when a closure
//!   that has the variable free is called (`vm_closure_dispatch`, the
//!   free-variable state sync), looked up by the variable's NAME. An anonymous
//!   state variable (a bare `$`, `__ANON_STATE#<id>__`) has a name no source
//!   text can spell, so only a compiled closure nested in this chunk that has
//!   it free (a thunk such as `($++ for ^3)`) can read it.

use super::CompiledCode;
use crate::symbol::Symbol;

impl CompiledCode {
    /// Fill [`CompiledCode::state_env_free`] and
    /// [`CompiledCode::state_meta_unread`]. Runs after `needs_env_sync` is
    /// final; a chunk whose `stmt_pool` holds a body that runs by name keeps
    /// both for every slot.
    // Cost: O(s * c * f + o + p), s = state slots of the chunk, c = closures
    // compiled in it, f = their free variables, o = ops, p = `stmt_pool`
    // slots; once per chunk, at finalize.
    pub(super) fn compute_state_slot_flags(&mut self) {
        let n = self.locals.len();
        let mut env_free = vec![false; n];
        let mut meta_unread = vec![false; n];
        if !self.state_locals.is_empty() && self.stmt_pool_only_compiled_closures() {
            let chunk_reflective = self.needs_reflective_capture || !self.stmt_pool.is_empty();
            for (slot, _) in &self.state_locals {
                let slot = *slot;
                let Some(name) = self.locals.get(slot) else {
                    continue;
                };
                env_free[slot] = !chunk_reflective
                    && Self::state_name_is_lexical_only(name)
                    && !self.needs_env_sync.get(slot).copied().unwrap_or(true)
                    && !self.dup_named_locals.get(slot).copied().unwrap_or(true);
                if name.contains(crate::ast::ANON_SCALAR_PARAM) {
                    let sym = Symbol::intern(name);
                    meta_unread[slot] = !self
                        .closure_compiled_codes
                        .iter()
                        .any(|c| c.free_var_syms.contains(&sym));
                }
            }
        }
        self.state_env_free = env_free;
        self.state_meta_unread = meta_unread;
    }

    /// Whether a `state` local's name can only be reached through its slot
    /// (or by the by-name readers the chunk-level checks above rule out): a
    /// `$`/`@`/`%` variable with an identifier name, no twigil.
    // Cost: O(1).
    fn state_name_is_lexical_only(name: &str) -> bool {
        if name.starts_with('&') {
            return false;
        }
        let bare = name.trim_start_matches(['$', '@', '%']);
        bare != "_"
            && bare
                .chars()
                .next()
                .is_some_and(|c| c.is_alphanumeric() || c == '_')
    }
}
