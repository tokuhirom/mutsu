//! Which execution context's routine tables a closure resolves its names
//! through (#18135, ADR-17216 §3.2).
//!
//! Every execution context (the main interpreter and each spawned thread)
//! holds its own routine tables, forked copy-on-write at spawn. A routine is
//! lexical in Raku, so a closure must resolve a by-name call through the
//! tables of the context that *wrote* it, not through whichever thread
//! happens to run it. A worker spawned early (at `BEGIN`, or by a module's
//! mainline during `use`) and fed closures through a `Channel` never re-forks,
//! so its own copy lacks every routine registered after its spawn: the call
//! misses (`Unknown function: ok`) or dispatches over a stale multi candidate
//! set.
//!
//! So a closure records a weak handle to the routine-table cell of the context
//! it was created in (`SubData::routine_ctx`). Invoked on another context whose
//! tables are not its creator's current ones, the closure runs with a
//! copy-on-write share of the creator's tables installed, and the caller's are
//! put back afterwards ([`Interpreter::enter_closure_routine_context`]). Writes
//! made during the call land in the share (copy-on-write), never in the
//! creator's cell, so a routine scope on one thread still cannot install its
//! inner subs where another thread resolves them.

use std::sync::{Arc, RwLock};

use super::fn_keys_index::SavedFnKeysIndex;
use super::routine_tables::RoutineTables;
use super::Interpreter;
use crate::value::RoutineContextHandle;

/// One execution context's routine-table cell (`TypeState::routines`).
pub(crate) type RoutineCell = RwLock<Arc<RoutineTables>>;

/// The caller's routine tables, replaced by
/// [`Interpreter::enter_closure_routine_context`] and handed back to
/// [`Interpreter::leave_closure_routine_context`], together with the caller's
/// base-name key index over them.
pub(crate) struct SavedRoutineTables {
    tables: Arc<RoutineTables>,
    keys_index: SavedFnKeysIndex,
    /// The registry write generation before the swap, and the one the swap
    /// assigned (see [`SwapGenerations`]).
    before: u64,
    assigned: u64,
}

/// How many `(installed tables, generation before)` pairs
/// [`SwapGenerations`] remembers.
const SWAP_GENERATIONS: usize = 8;

/// The registry write generation each recent routine-table swap assigned
/// (#14812).
///
/// A generation names the content of the registry *and* of the installed
/// routine tables, so a swap must move it. A fresh value per swap, though,
/// made a worker that calls a closure created on another thread once per
/// loop iteration retire every memo keyed by it twice per iteration. Swapping
/// the same creator tables in from the same starting generation installs the
/// same content, so it is given the same generation again; leaving a call
/// that wrote nothing puts the starting generation back. A memo filled inside
/// the call (or outside it) then stays valid for the next one.
#[derive(Default)]
pub(crate) struct SwapGenerations {
    entries: Vec<SwapGeneration>,
}

struct SwapGeneration {
    /// The installed tables. A `Weak` keeps the allocation's address from
    /// being reused while the entry lives, without keeping the tables (or
    /// forcing their owner's next write to copy them).
    tables: std::sync::Weak<RoutineTables>,
    before: u64,
    assigned: u64,
}

impl SwapGenerations {
    /// The generation for installing `tables` over content named `before`.
    // Cost: O(SWAP_GENERATIONS).
    fn assigned(&mut self, tables: &Arc<RoutineTables>, before: u64) -> u64 {
        let weak = Arc::downgrade(tables);
        if let Some(entry) = self
            .entries
            .iter()
            .find(|e| e.before == before && std::sync::Weak::ptr_eq(&e.tables, &weak))
        {
            return entry.assigned;
        }
        let assigned = crate::runtime::registry_gen::next_generation();
        if self.entries.len() >= SWAP_GENERATIONS {
            self.entries.remove(0);
        }
        self.entries.push(SwapGeneration {
            tables: weak,
            before,
            assigned,
        });
        assigned
    }
}

impl Interpreter {

    /// Install the current routine tables of the context a closure was created
    /// in, when they are not what this context resolves through already.
    /// Returns what to restore, or `None` when nothing changed (this context
    /// is the creator, the creator's tables are the ones installed here, or the
    /// creator is gone or unrecorded).
    // Cost: O(1): a weak upgrade, and for a closure from another context one
    // read lock of the creator's cell and a pointer compare.
    #[inline]
    pub(crate) fn enter_closure_routine_context(
        &mut self,
        creator: &RoutineContextHandle,
    ) -> Option<SavedRoutineTables> {
        if creator.is_unset() || creator.points_to(Arc::as_ptr(&self.types.routines).cast()) {
            return None;
        }
        self.enter_foreign_routine_context(creator)
    }

    #[cold]
    fn enter_foreign_routine_context(
        &mut self,
        creator: &RoutineContextHandle,
    ) -> Option<SavedRoutineTables> {
        let any = creator.upgrade()?;
        let cell = any.downcast_ref::<RoutineCell>()?;
        // Mid-materialization (between taking deferred registrations out
        // and replaying them), the creator's coherent earlier tables (#22503).
        let theirs = {
            let current = cell.read().unwrap_or_else(|e| e.into_inner());
            match &current.materializing_from {
                Some(before) => Arc::clone(before),
                None => Arc::clone(&*current),
            }
        };
        let mut ours = self
            .types
            .routines
            .write()
            .unwrap_or_else(|e| e.into_inner());
        if Arc::ptr_eq(&theirs, &ours) {
            return None;
        }
        let saved = std::mem::replace(&mut *ours, Arc::clone(&theirs));
        drop(ours);
        let before = self.types.registry_write_generation();
        let assigned = self.types.swap_generations.assigned(&theirs, before);
        drop(theirs);
        // The base-name key index (`fn_keys_by_base`) describes the functions
        // map it was filled from, and it is not tagged with that map's
        // version: over the creator's map it would answer the caller's keys
        // (an inner `sub` the caller's map lacks reads as unregistered, or one
        // it has as registered). Set the caller's index aside and start an
        // empty one over the installed map.
        let keys_index = self.dispatch.take_fn_keys_index();
        self.set_routine_generation(assigned);
        Some(SavedRoutineTables {
            tables: saved,
            keys_index,
            before,
            assigned,
        })
    }

    /// Put back what [`Self::enter_closure_routine_context`] replaced.
    // Cost: O(1).
    pub(crate) fn leave_closure_routine_context(&mut self, saved: SavedRoutineTables) {
        *self
            .types
            .routines
            .write()
            .unwrap_or_else(|e| e.into_inner()) = saved.tables;
        self.dispatch.restore_fn_keys_index(saved.keys_index);
        // Nothing was written during the call (the generation is still the one
        // the swap assigned, and no other thread published a registry write):
        // the content before the call is back, and so is its generation.
        let generation = if self.types.registry_write_generation() == saved.assigned {
            saved.before
        } else {
            crate::runtime::registry_gen::next_generation()
        };
        self.set_routine_generation(generation);
    }

    /// Set the registry write generation: memos keyed by it cover what the
    /// routine tables answer. `fn_resolve_gen` mirrors the installed
    /// functions map's version, so the memos tagged with it follow the swap:
    /// a version names one map content, so the ones tagged with the newly
    /// installed map's version are valid again and the rest are retired.
    // Cost: O(1).
    fn set_routine_generation(&mut self, generation: u64) {
        self.types
            .registry_write_gen
            .store(generation, std::sync::atomic::Ordering::Relaxed);
        self.sync_fn_resolve_gen();
    }
}

impl crate::runtime::type_state::TypeState {
    /// The handle a closure created now records: this context's routine-table
    /// cell.
    // Cost: O(1), one weak-count increment.
    #[inline]
    pub(crate) fn routine_context_handle(&self) -> RoutineContextHandle {
        let cell: std::sync::Weak<RoutineCell> = Arc::downgrade(&self.routines);
        let cell: std::sync::Weak<dyn std::any::Any + Send + Sync> = cell;
        RoutineContextHandle::new(cell)
    }
}
