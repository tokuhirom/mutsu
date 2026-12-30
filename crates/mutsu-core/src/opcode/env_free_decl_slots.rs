//! The static half of the env-free declaration predicate
//! (`Interpreter::env_free_decl_slot`, `vm_decl_lane.rs`), memoized per chunk.
//!
//! A `my $x = ...` declaration asks that predicate twice, in `SetVarDynamic`
//! and in `SetLocalDecl`'s fast store, and most of what it asks is a fact
//! about the chunk and the slot that never changes once the chunk is built:
//! the slot's binding descriptor, its env-sync and duplicate-name bits, the
//! chunk's `our`/`state` locals and the boxing sets. Evaluated per
//! declaration that was ~300 instructions; this memo answers it with one
//! indexed load, and the predicate keeps asking only the process latches and
//! the interpreter state that can change between executions (#18274).

use super::{CompiledCode, OpCode};
use crate::value::Value;

/// The slot's static checks hold (see [`CompiledCode::env_free_decl_static`]).
pub const ENV_FREE_DECL_OK: u16 = 1;
/// The slot is a lean term (`lean_readonly_term_slot` or
/// `lean_bound_term_slot`): no env presence at all.
pub const ENV_FREE_DECL_LEAN_TERM: u16 = 2;
/// The slot is a `lean_bound_term_slot`.
pub const ENV_FREE_DECL_LEAN_BOUND: u16 = 4;
/// The static checks hold for a plain `@` lexical
/// (`BindingFlags::simple_array_local`), which only the `my @x = <list>` lane
/// asks. Kept apart from [`ENV_FREE_DECL_OK`], whose readers serve `$`
/// scalars.
pub const ENV_FREE_DECL_ARRAY: u16 = 8;
/// With [`ENV_FREE_DECL_ARRAY`]: the slot is mirrored into the env
/// (`needs_env_sync`), so the lane writes that mirror as the general store
/// does. Every other static check holds.
pub const ENV_FREE_DECL_ARRAY_SYNCED: u16 = 16;
/// [`ENV_FREE_DECL_ARRAY`] for a plain `%` lexical
/// (`BindingFlags::simple_hash_local`), which only the `my %h = <pairs>`
/// lane asks.
pub const ENV_FREE_DECL_HASH: u16 = 32;
/// [`ENV_FREE_DECL_ARRAY_SYNCED`] for [`ENV_FREE_DECL_HASH`].
pub const ENV_FREE_DECL_HASH_SYNCED: u16 = 64;
/// A plain `@`/`%` lexical that every check of [`ENV_FREE_DECL_ARRAY`] /
/// [`ENV_FREE_DECL_HASH`] admits but one: a closure captures it, so its
/// declaration puts it in a cell (`needs_cell_captured_containers`). Never
/// set with those bits. Only a reader that makes no closure itself, and
/// boxes the slot before anything else runs the chunk, may serve it.
pub const ENV_FREE_DECL_CELLED: u16 = 128;
/// The staging array of `my ($a, $b) = EXPR` when the targets' `Index` reads
/// are all that uses it: its store may keep a List as it is.
pub const ENV_FREE_DECL_STAGING: u16 = 256;

impl CompiledCode {
    /// The memoized static facts of slot `idx` for a non-`:=`-scalar
    /// declaration: [`ENV_FREE_DECL_OK`] when every chunk-static condition of
    /// the env-free predicate holds, plus the lean-term bits the predicate's
    /// dynamic half still needs. `0` = the static half already declines.
    // Cost: O(1) after the first call per chunk; O(L * (o + s)) once, L =
    // locals, o / s = `our` / `state` locals.
    #[inline]
    pub fn env_free_decl_static(&self, idx: usize) -> u16 {
        let slots = self.env_free_decl_slots.get_or_init(|| {
            (0..self.locals.len())
                .map(|i| self.env_free_decl_compute(i))
                .collect()
        });
        slots.get(idx).copied().unwrap_or(0)
    }

    /// Whether `$x` in slot `idx` lives in the slot and nowhere else: no code
    /// reads it by name, and no closure shares it through a cell. As
    /// [`ENV_FREE_DECL_OK`], but another block may declare the same name in a
    /// slot of its own (the frame then keeps an env mirror that follows the
    /// running block's writes).
    // Cost: O(1) expected (hash-set probes).
    pub fn scalar_lives_in_slot(&self, idx: usize) -> bool {
        self.simple_scalar_local_desc(idx).is_some()
            && !self.needs_env_sync.get(idx).copied().unwrap_or(true)
            && !self.needs_reflective_capture
            && !self.stmt_pool_runs_by_name()
            && self.our_locals.is_empty()
            && self.state_locals.is_empty()
            && !self.rebound_slots.contains(&(idx as u32))
            && !self.needs_cell_ref_capture_slots.contains(&(idx as u32))
            && self.locals_sym.get(idx).is_some_and(|sym| {
                !self.needs_cell_named_sub.contains(sym)
                    && !self.needs_cell_escaping_our_sub.contains(sym)
                    && !self.self_capture_decl_locals.contains(sym)
                    && !self.needs_cell_captured_containers.contains(sym)
            })
    }

    /// [`Self::scalar_lives_in_slot`] for a sigilless term (`\z`): no closure,
    /// by-name read or stashed body reaches it, and no other declaration of
    /// this chunk shares its name.
    // Cost: O(1) expected (hash-set probes).
    pub fn term_lives_in_slot(&self, idx: usize) -> bool {
        self.lean_sigilless_param_slot(idx)
            && !self.stmt_pool_runs_by_name()
            && self.our_locals.is_empty()
            && self.state_locals.is_empty()
            && !self.needs_cell_ref_capture_slots.contains(&(idx as u32))
            && self.locals_sym.get(idx).is_some_and(|sym| {
                !self.needs_cell_named_sub.contains(sym)
                    && !self.needs_cell_escaping_our_sub.contains(sym)
                    && !self.self_capture_decl_locals.contains(sym)
                    && !self.needs_cell_captured_containers.contains(sym)
            })
    }

    /// Whether slot `idx` is a destructuring's staging array. The scope exits
    /// that give a shadowed name back leave it out: each one is written and
    /// read by its own declaration alone.
    // Cost: O(1).
    pub(super) fn is_staging_name(&self, idx: usize) -> bool {
        self.locals
            .get(idx)
            .is_some_and(|name| name == "@__destructure_tmp__")
    }

    /// Whether slot `idx` is a destructuring's staging array that nothing
    /// reads but `GetLocal; LoadConst <Int>; Index`, element by element.
    // Cost: O(1); O(n + l) for such a slot, n = the chunk's ops, l = its locals.
    fn staging_array_only_indexed(&self, idx: usize) -> bool {
        self.is_staging_name(idx)
            // (A by-name reader marks one slot of the name.)
            && (0..self.locals.len()).all(|slot| {
                !self.is_staging_name(slot)
                    || !self.needs_env_sync.get(slot).copied().unwrap_or(true)
            })
            && !self.needs_cell_ref_capture_slots.contains(&(idx as u32))
            && !self.rebound_slots.contains(&(idx as u32))
            && self.locals_sym.get(idx).is_some_and(|sym| {
                !self.needs_cell_captured_containers.contains(sym)
                    && !self.needs_cell_named_sub.contains(sym)
            })
            && self.ops.iter().enumerate().all(|(at, op)| {
                !matches!(op, OpCode::GetLocal(slot) if *slot as usize == idx)
                    || matches!(
                        self.ops.get(at + 1..at + 3),
                        Some([OpCode::LoadConst(index), OpCode::Index { is_positional: true }])
                            if self
                                .constants
                                .get(*index as usize)
                                .and_then(Value::as_int)
                                .is_some_and(|i| i >= 0)
                    )
            })
    }

    // Cost: O(1) expected (hash-set probes).
    fn env_free_decl_compute(&self, idx: usize) -> u16 {
        if self.staging_array_only_indexed(idx) {
            return ENV_FREE_DECL_STAGING;
        }
        let lean_bound = self.lean_bound_term_slot(idx);
        let lean_term = self.lean_readonly_term_slot(idx) || lean_bound;
        let mut bits = 0;
        if lean_term {
            bits |= ENV_FREE_DECL_LEAN_TERM;
        }
        if lean_bound {
            bits |= ENV_FREE_DECL_LEAN_BOUND;
        }
        let array = !lean_term
            && self
                .binding_descs
                .get(idx)
                .is_some_and(|d| d.flags.simple_array_local());
        let hash = !lean_term
            && self
                .binding_descs
                .get(idx)
                .is_some_and(|d| d.flags.simple_hash_local());
        if !lean_term && !array && !hash && self.simple_scalar_local_desc(idx).is_none() {
            return bits;
        }
        // Nothing reads the slot by name, and no sibling slot shares the name.
        // A plain `@` slot read by name is still served: its lane writes the
        // env mirror too (`ENV_FREE_DECL_ARRAY_SYNCED`).
        let synced = self.needs_env_sync.get(idx).copied().unwrap_or(true);
        if (synced && !array && !hash) || self.dup_named_locals.get(idx).copied().unwrap_or(true) {
            return bits;
        }
        // The chunk-static half of `mirrors_all_params` (its process latch is
        // asked at run time). A routine whose pool holds only compiled
        // closure literals keeps the lane: such a closure reaches this
        // chunk's locals through its upvalues, which the capture lists below
        // and `needs_env_sync` already account for.
        if !lean_term && (self.needs_reflective_capture || self.stmt_pool_runs_by_name()) {
            return bits;
        }
        if !self.our_locals.is_empty() || !self.state_locals.is_empty() {
            return bits;
        }
        let Some(sym) = self.locals_sym.get(idx).copied() else {
            return bits;
        };
        if self.needs_cell_named_sub.contains(&sym)
            || self.needs_cell_ref_capture_slots.contains(&(idx as u32))
            || self.needs_cell_escaping_our_sub.contains(&sym)
            || self.self_capture_decl_locals.contains(&sym)
        {
            return bits;
        }
        if self.needs_cell_captured_containers.contains(&sym) {
            return if (array || hash) && !self.rebound_slots.contains(&(idx as u32)) {
                bits | ENV_FREE_DECL_CELLED
            } else {
                bits
            };
        }
        bits | if array {
            ENV_FREE_DECL_ARRAY
                | if synced {
                    ENV_FREE_DECL_ARRAY_SYNCED
                } else {
                    0
                }
        } else if hash {
            ENV_FREE_DECL_HASH | if synced { ENV_FREE_DECL_HASH_SYNCED } else { 0 }
        } else {
            ENV_FREE_DECL_OK
        }
    }
}
