//! The static half of a plain scalar store's fast path, settled once per
//! store site (#19537).
//!
//! `exec_set_local_scalar_fast` asks, on every `$x = v` / `$x += v`, a list
//! of questions about the slot. Some of them have the same answer for the
//! whole life of the chunk, because `CompiledCode` never changes once built:
//! the slot's binding description, its declared constraint, whether the chunk
//! has `our` locals, whether the slot mirrors into the env, whether it is a
//! `state` variable. A JIT store site whose answers are all "nothing to do"
//! calls `Interpreter::exec_set_local_scalar_lean`, which asks only the
//! dynamic questions, in the same order and through the same code, inlined
//! into the shim instead of reached through the interpreter's wrapper layers.
//! A store any dynamic question declines runs the ordinary path from the
//! unchanged stack.

use super::*;
use crate::binding_desc::DeclaredConstraint;

/// A store site's proof that the static terms of the scalar fast path are
/// all clear. Built only by [`LeanStoreSlot::of`].
#[derive(Clone, Copy, Debug)]
pub(crate) struct LeanStoreSlot(());

impl LeanStoreSlot {
    /// The proof for a store to `code`'s local `idx`, when every static term
    /// of `exec_set_local_scalar_fast` is clear:
    ///
    /// * the slot is a simple scalar local (`simple_scalar_local_desc`);
    /// * its declaration proved it untyped, so neither the native-int unbox
    ///   nor the typed branch applies;
    /// * the chunk has no `our` locals to sync;
    /// * the slot does not mirror into the env (`needs_env_sync`);
    /// * it is not a `state` variable, so there is nothing to publish.
    // Cost: O(s) once per store site, s = the chunk's `state` locals.
    pub(crate) fn of(code: &CompiledCode, idx: usize) -> Option<Self> {
        let clear = idx < code.locals.len()
            && code.simple_scalar_local_desc(idx).is_some()
            && code.declared_constraint(idx) == DeclaredConstraint::Untyped
            && code.our_locals.is_empty()
            && !code.needs_env_sync.get(idx).copied().unwrap_or(true)
            && code.state_key_for_slot(idx).is_none();
        clear.then_some(LeanStoreSlot(()))
    }
}
