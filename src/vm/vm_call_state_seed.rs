//! Frame entry for a routine with `state` variables: fill each `state` slot
//! from the persisted store, and seed it from the env by name only when the
//! store has no value for it yet.
//!
//! Every call path used to seed *all* locals from the env by name first and
//! then overwrite the `state` slots from the store. For a `state` slot the
//! seed is dead work on every call after the variable is initialized, and it
//! is the expensive kind: a `state` variable's name is bound in no caller, so
//! the lookup walks the whole env chain to miss (#7573: `state.t`'s
//! `sub foo () {$ = 42}; for ^N { $ = foo }` spent ~1.1k Ir per call there).
//!
//! Frame exit is the mirror image: [`Interpreter::sync_routine_state_locals`]
//! persists each `state` slot back into the store.

use super::*;

impl Interpreter {
    /// Load `code`'s persisted `state` values into the frame. A slot whose
    /// keys all miss the store (the variable is not initialized yet) gets the
    /// by-name env seed its frame entry skipped (see [`crate::vm::vm_call_state_seed::is_state_slot`]),
    /// so the frame holds exactly what seeding every slot and then loading the
    /// store produced. `seeded` says whether the caller already seeded every
    /// slot by name (a hand-built chunk with no `locals_sym`).
    // Cost: O(s), s = state slots of `code`, on a call whose state is
    // initialized; plus O(s^2 + env-chain depth) per uninitialized slot.
    pub(super) fn load_routine_state_locals(&mut self, code: &CompiledCode, seeded: bool) {
        for (slot, key) in &code.state_locals {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            if let Some(val) = self.lexicals.get_state_var(scoped_key) {
                self.locals[*slot] = val.clone();
                continue;
            }
            if seeded {
                continue;
            }
            // Seed only if no key of this slot hits: a hit, wherever it sits
            // in the list, overwrote the seed before.
            let any_hit = code.state_locals.iter().any(|(s, k)| {
                *s == *slot
                    && self
                        .lexicals
                        .get_state_var(self.lexicals.scoped_state_key(*k))
                        .is_some()
            });
            if !any_hit
                && let Some(sym) = code.locals_sym.get(*slot)
                && let Some(val) = self.env().get_sym(*sym)
            {
                self.locals[*slot] = val.clone();
            }
        }
    }

    /// Frame exit for a routine with `state` variables: persist each `state`
    /// slot back into the store. The env copy is preferred over the slot,
    /// because a method such as `.push` may have mutated the env's value in
    /// place while the slot is stale; an env-free slot
    /// (`CompiledCode::state_env_free`) has no env copy, so its slot is read
    /// without probing the env chain by name to a miss. The steady state --
    /// the store already holds the variable's cell -- returns before cloning
    /// anything (#7573).
    // Cost: O(s * d), s = state slots of `code`, d = env-chain depth of a
    // by-name probe (none for an env-free slot).
    pub(super) fn sync_routine_state_locals(&mut self, code: &CompiledCode) {
        for (slot, key) in &code.state_locals {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            let env_free = code.state_env_free.get(*slot).copied().unwrap_or(false);
            let current = if env_free {
                self.locals.get(*slot)
            } else {
                self.env()
                    .get(&code.locals[*slot])
                    .or_else(|| self.locals.get(*slot))
            };
            let Some(current) = current else {
                continue;
            };
            if self.lexicals.state_var_holds(scoped_key, current) {
                continue;
            }
            let val = current.clone();
            self.sync_state_var(scoped_key, val);
        }
    }
}

/// Whether `slot` of `code` holds a `state` variable, so the by-name seed
/// at frame entry is left to [`crate::runtime::Interpreter::load_routine_state_locals`].
// Cost: O(s), s = state slots of `code` (a handful); O(1) when it has none.
#[inline]
pub(super) fn is_state_slot(code: &CompiledCode, slot: usize) -> bool {
    !code.state_locals.is_empty() && code.state_locals.iter().any(|(s, _)| *s == slot)
}
