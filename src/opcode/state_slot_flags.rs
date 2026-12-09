//! What `StateVarInit` may leave out of the env for each `state` slot, computed
//! once when a chunk is finalized (#7573).
//!
//! On every execution `StateVarInit` used to mirror the variable into the env
//! and publish its `__mutsu_state_key::<name>` metadata entry. In a routine's
//! fresh call scope that cost two env probes that walk the chain to a miss and
//! an insert that allocated the scope's table, dropped again on return, even
//! when nothing ever reads either by name.
//!
//! Both apply only to an ANONYMOUS state variable with a minted name (a bare
//! `$`, `__ANON_STATE#<id>__`): no source text can spell it, so no `EVAL`,
//! symbolic lookup, pseudo-package, callee or same-named variable elsewhere can
//! reach it by name. A named `state` variable keeps both, since the env mirror
//! is load-bearing for it in ways the static analyses do not see (a typed
//! `state Int $t`'s store, a same-named `state $n` in a sibling routine's
//! branch). Nor does the collapsed `__ANON_STATE#` an explicit `state $`
//! declarator gets: every such declaration shares that one name, so a by-name
//! read can find another variable under it (roast S02-names/bare-sigil.t).
//!
//! - **The variable** (`state_env_free`). The slot and the state store share
//!   one cell, so the env copy matters only to a by-name reader. Besides being
//!   anonymous, the slot must have no compiler-emitted by-name reader
//!   (`needs_env_sync`), and the chunk no reflective access
//!   (`needs_reflective_capture`) and no `stmt_pool` body that runs by name
//!   against the env --
//!   the static conditions of the env-free declaration lane for a `my`
//!   (`vm_decl_lane::env_free_scalar_bind_static`).
//! - **The metadata entry** (`state_meta_unread`). It is read when a closure
//!   that has the variable free is called (`vm_closure_dispatch`, the
//!   free-variable state sync), looked up by the variable's NAME, so for an
//!   anonymous variable only a compiled closure nested in this chunk that has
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
                if !Self::is_minted_anon_state_name(name) {
                    continue;
                }
                env_free[slot] = !chunk_reflective
                    && !self.needs_env_sync.get(slot).copied().unwrap_or(true)
                    && !self.dup_named_locals.get(slot).copied().unwrap_or(true);
                let sym = Symbol::intern(name);
                meta_unread[slot] = !self
                    .closure_compiled_codes
                    .iter()
                    .any(|c| c.free_var_syms.contains(&sym));
            }
        }
        self.state_env_free = env_free;
        self.state_meta_unread = meta_unread;
    }

    /// `__ANON_STATE#<id>__`: the name the parser mints for one bare `$`,
    /// unique to that occurrence.
    // Cost: O(n), n = name length.
    fn is_minted_anon_state_name(name: &str) -> bool {
        name.strip_prefix(crate::ast::ANON_SCALAR_PARAM)
            .and_then(|rest| rest.strip_suffix("__"))
            .is_some_and(|id| !id.is_empty() && id.bytes().all(|b| b.is_ascii_digit()))
    }

    /// Whether a `SetVarDynamic` op naming constant `name_idx` declares a
    /// lean anonymous `state` scalar, whose declaration step needs nothing:
    /// a minted anonymous name whose slot is env-free and whose metadata
    /// entry has no reader (both flags above). Every effect of that op is
    /// keyed by the variable's name -- the dynamic flag, the type constraint,
    /// the atomic key, the readonly mark, and the block/loop declaration sets
    /// that a by-name restore or a closure's per-iteration capture consult --
    /// and nothing can reach this name: no source text spells it, no closure
    /// has it free, and the env never holds it. `StateVarInit` unmarks the
    /// slot itself on every execution. The op's own flags (`Keep`, not
    /// dynamic, untyped, not a bind) are the caller's to check.
    // Cost: O(k) after the first call per chunk, k = lean anonymous `state`
    // declarations of the chunk (almost always 0 or 1); O(o + L) once, o =
    // ops, L = locals.
    pub(crate) fn lean_anon_state_decl(&self, name_idx: u32) -> bool {
        if self.state_locals.is_empty() {
            return false;
        }
        self.lean_anon_state_decl_names
            .get_or_init(|| self.lean_anon_state_decl_compute())
            .contains(&name_idx)
    }

    /// Whether `op` is a `SetVarDynamic` with nothing to do: the declaration
    /// of a lean anonymous `state` scalar ([`Self::lean_anon_state_decl`]),
    /// which keeps its binding (`DeclReset::Keep`), is not dynamic, has no
    /// type to seed and is no `:=` bind.
    // Cost: as `lean_anon_state_decl`.
    #[inline]
    pub(crate) fn set_var_dynamic_is_inert(&self, op: &crate::opcode::OpCode) -> bool {
        matches!(
            op,
            crate::opcode::OpCode::SetVarDynamic {
                name_idx,
                dynamic: false,
                reset: crate::opcode::DeclReset::Keep,
                type_follows: false,
                bind_declaration: false,
                ..
            } if self.lean_anon_state_decl(*name_idx)
        )
    }

    // Cost: O(o + L), o = ops, L = locals.
    fn lean_anon_state_decl_compute(&self) -> Box<[u32]> {
        let mut names = Vec::new();
        for op in &self.ops {
            let crate::opcode::OpCode::SetVarDynamic { name_idx, .. } = op else {
                continue;
            };
            let Some(name) = self
                .constants
                .get(*name_idx as usize)
                .and_then(|c| c.as_str())
            else {
                continue;
            };
            if !Self::is_minted_anon_state_name(name) {
                continue;
            }
            let slots: Vec<usize> = (0..self.locals.len())
                .filter(|&i| self.locals[i] == name)
                .collect();
            if let [slot] = slots[..]
                && self.state_env_free.get(slot).copied().unwrap_or(false)
                && self.state_meta_unread.get(slot).copied().unwrap_or(false)
                && !names.contains(name_idx)
            {
                names.push(*name_idx);
            }
        }
        names.into_boxed_slice()
    }

    /// Whether some local of this chunk can reach the env by name: any slot
    /// but a lean anonymous `state` scalar's (env-free, its metadata entry
    /// unread), which neither mirrors into the env nor publishes a key there.
    /// A routine body whose locals are all such slots writes nothing a caller
    /// could see through its env, so it needs no env boundary of its own for
    /// them (`call_compiled_function_fast`).
    // Cost: O(1) for a chunk without `state`; else O(L), L = locals.
    pub(crate) fn has_env_reaching_locals(&self) -> bool {
        if self.state_locals.is_empty() {
            return !self.locals.is_empty();
        }
        (0..self.locals.len()).any(|i| {
            !(self.state_env_free.get(i).copied().unwrap_or(false)
                && self.state_meta_unread.get(i).copied().unwrap_or(false))
        })
    }
}
