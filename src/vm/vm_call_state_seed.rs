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

/// What [`Interpreter::enter_light_steps`] replaced, for the frame's exit.
#[must_use]
pub(super) struct LightSteps {
    state_scope: Option<Option<crate::state_scope::StateScopeId>>,
    /// Whether a samewith context was pushed.
    samewith: bool,
}

impl Interpreter {
    /// Frame entry of a light call: the steps for what the body keeps or names
    /// (ADR-23784 D2). Its `state` variables are loaded under the scope their
    /// keys resolve in, and a body that calls `samewith` gets the context that
    /// says which routine to call again. The answer goes to
    /// [`Self::leave_light_steps`], or to [`Self::unwind_light_steps`].
    // Cost: O(1) without `state`; else as `load_routine_state_locals`.
    #[inline]
    pub(super) fn enter_light_steps(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
    ) -> LightSteps {
        if cf.code.uses_samewith || cf.code.has_once || !cf.code.state_locals.is_empty() {
            return self.enter_light_steps_needed(cf, func_name_sym);
        }
        LightSteps {
            state_scope: None,
            samewith: false,
        }
    }

    /// [`Self::enter_light_steps`] for a body with a step to take, out of line
    /// so its locals are no part of every call's native frame.
    // Cost: as `enter_light_steps`.
    #[inline(never)]
    fn enter_light_steps_needed(
        &mut self,
        cf: &CompiledFunction,
        func_name_sym: Symbol,
    ) -> LightSteps {
        // A candidate its family's dispatcher value runs keeps the dispatcher's
        // context: the name may mean nothing here.
        let samewith = cf.code.uses_samewith && !self.samewith_context_is_family_of(func_name_sym);
        if samewith {
            self.dispatch
                .push_samewith_context(func_name_sym.as_str(), None, None);
        }
        // The flag of a `FIRST` is kept per state scope too.
        if cf.code.state_locals.is_empty() && !cf.code.has_once {
            return LightSteps {
                state_scope: None,
                samewith,
            };
        }
        // A qualified call (`R::a(...)`) arrives under its spelled name.
        let short = crate::qualified::last_segment(func_name_sym);
        let state_scope = self.enter_routine_state_scope(cf, short.as_str(), short);
        let seeded = cf.code.locals_sym.len() != cf.code.locals.len();
        self.load_routine_state_locals(&cf.code, seeded);
        LightSteps {
            state_scope,
            samewith,
        }
    }

    /// The exit of [`Self::enter_light_steps`], while the callee's slots and
    /// env are still in place.
    // Cost: O(1) without `state`; else as `sync_routine_state_locals`.
    #[inline]
    pub(super) fn leave_light_steps(&mut self, cf: &CompiledFunction, steps: LightSteps) {
        if !cf.code.state_locals.is_empty() {
            self.sync_routine_state_locals(&cf.code);
        }
        if steps.samewith || steps.state_scope.is_some() {
            self.unwind_light_steps(steps);
        }
    }

    /// Take the steps' contexts away without storing anything: a Rust panic
    /// left the body, whose slots are gone.
    // Cost: O(1).
    #[inline(never)]
    pub(super) fn unwind_light_steps(&mut self, steps: LightSteps) {
        self.lexicals.leave_routine_state_scope(steps.state_scope);
        if steps.samewith {
            self.dispatch.pop_samewith_context();
        }
    }

    /// Load `code`'s persisted `state` values into the frame. A slot whose
    /// keys all miss the store (the variable is not initialized yet) gets the
    /// by-name env seed its frame entry skipped (see [`crate::vm::vm_call_state_seed::is_state_slot`]),
    /// so the frame holds exactly what seeding every slot and then loading the
    /// store produced. `seeded` says whether the caller already seeded every
    /// slot by name (a hand-built chunk with no `locals_sym`).
    // Cost: O(s), s = state slots of `code`, on a call whose state is
    // initialized; plus O(s^2 + env-chain depth) per uninitialized slot.
    pub(super) fn load_routine_state_locals(&mut self, code: &CompiledCode, seeded: bool) {
        for (slot, key) in code.frame_state_locals() {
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

    /// Frame entry of a light closure call for the closure's `state` variables:
    /// open the scope their keys resolve in, which is this clone's own, and load
    /// the values it kept. `None` for a body without any.
    // Cost: O(s), s = state slots of `code`; O(1) without any.
    #[inline]
    pub(super) fn enter_closure_state(
        &mut self,
        data: &crate::value::SubData,
        code: &CompiledCode,
    ) -> Option<crate::vm::vm_call_state_guard::StateScopeGuard> {
        if code.state_locals.is_empty() {
            return None;
        }
        // A `multi` candidate is one clone, whichever object of it is called.
        let scope = match code.single_clone {
            0 => self.callable_state_scope(data),
            clone => clone.into(),
        };
        let guard = crate::vm::vm_call_state_guard::StateScopeGuard::new(self, Some(scope));
        for (slot, key) in code.frame_state_locals() {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            if let Some(val) = self.lexicals.get_state_var(scoped_key) {
                self.locals[*slot] = val.clone();
            }
        }
        Some(guard)
    }

    /// The exit of [`Self::enter_closure_state`], while the closure's slots are
    /// in place and its scope is open: hand the value of each slot back. A
    /// variable whose declaration has not run keeps none.
    // Cost: O(s), s = state slots of `code`.
    pub(super) fn sync_closure_state_locals(&mut self, code: &CompiledCode) {
        for (slot, key) in code.frame_state_locals() {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            let Some(held) = self.locals.get(*slot) else {
                continue;
            };
            let kept = match self.lexicals.get_state_var(scoped_key) {
                None => true,
                Some(stored) => stored.is_container_ref() && stored.same_binding(held),
            };
            if kept || self.lexicals.state_var_holds(scoped_key, held) {
                continue;
            }
            let val = held.clone();
            self.sync_state_var(scoped_key, val);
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
        for (slot, key) in code.frame_state_locals() {
            let scoped_key = self.lexicals.scoped_state_key(*key);
            // The declaration has not run yet (the call returned before it):
            // what the slot or the env holds is another variable of the name.
            // While the slot still holds the stored cell there is nothing to
            // write back, and a by-name probe could find such a variable too.
            match self.lexicals.get_state_var(scoped_key) {
                None => continue,
                Some(stored)
                    if stored.is_container_ref()
                        && self
                            .locals
                            .get(*slot)
                            .is_some_and(|held| stored.same_binding(held)) =>
                {
                    continue;
                }
                Some(_) => {}
            }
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

/// Whether `code` depends on which clone of its routine is called: `state` and
/// `once` values are keyed by the clone registered under the routine's name
/// and by op position in the chunk that name resolves to, and `samewith` calls
/// that name again. An entry that holds a code value (it may be a `.clone`) or
/// another compilation of the routine leaves such a call to the paths that
/// resolve the clone.
// Cost: O(1).
#[inline]
pub(super) fn depends_on_clone(code: &CompiledCode) -> bool {
    !code.state_locals.is_empty() || code.has_once || code.uses_samewith
}

/// Whether `slot` of `code` holds a `state` variable, so the by-name seed
/// at frame entry is left to [`crate::runtime::Interpreter::load_routine_state_locals`].
// Cost: O(s), s = state slots of `code` (a handful); O(1) when it has none.
#[inline]
pub(super) fn is_state_slot(code: &CompiledCode, slot: usize) -> bool {
    !code.state_locals.is_empty() && code.state_locals.iter().any(|(s, _)| *s == slot)
}
