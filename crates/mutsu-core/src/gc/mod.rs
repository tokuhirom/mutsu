//! GC Level 1a: the Bacon-Rajan cycle collector on `Arc` (ADR-0001 / ADR-0002 /
//! ADR-0003, `docs/gc-level1-detailed-design.md`). **Default on** since
//! 2026-07-05 (ADR-0003 §5); `MUTSU_GC=off` disarms it.
//!
//! - [`gc_ptr`] — [`Gc<T>`], its Bacon-Rajan node header, the [`Trace`] trait,
//!   and the process-global cycle-candidate buffer. Every container-kind
//!   `Value` variant is a `Gc<_>` node (layer 3a migration, complete).
//! - [`collect`] — the synchronous trial-deletion collector that reclaims
//!   cycles from the candidate buffer.
//! - [`safepoint`] — the trigger policy (ADR-0003 adaptive size threshold, or
//!   the `MUTSU_GC_EVERY_CANDIDATE` stress period) and the GC consumer called
//!   by `vm_poll` at re-entry boundaries (dispatch backedge).
//! - [`stw`] — the cooperative stop-the-world (design §6.1): a collect waits
//!   until every other mutator thread is parked at a safepoint or inside a
//!   registered blocking wait, then scans.
//! - [`root_visitor`] — the [`RootVisitor`] trait and `visit_*` helpers used by
//!   `Interpreter::visit_roots` / `Env::visit_values` to enumerate every
//!   `Value` reachable from execution state (§11 steps 1-2; verification /
//!   future tracing infra — the candidate-buffer collector does not consume it).

#[cfg(test)]
mod borrow_shapes;
mod candidate_slot;
mod collect;
mod collect_flat;
mod gc_ptr;
mod generations;
mod interpreter_thread;
mod parked;
mod root_visitor;
mod safepoint;
pub mod stats;
mod stw;
#[cfg(not(target_arch = "wasm32"))]
mod stw_help;
#[cfg(not(target_arch = "wasm32"))]
pub use stw_help::{HelpHooks, install_help_hooks};

pub use collect::collect_at_program_end;
#[cfg(test)]
pub use collect::collect_cycles;
#[cfg(test)]
pub use gc_ptr::drain_candidates;
pub use gc_ptr::{
    ContainerMakeMut, ErasedGc, Gc, GcBox, SpareNode, Trace, WeakGc, enter_mutator_worker,
    exit_mutator_worker, gc_contents_mut, gc_enabled,
};
pub use interpreter_thread::register_interpreter_thread;
pub use parked::note_shared_edge;
pub use root_visitor::{RootVisitor, visit_map_values, visit_opt, visit_slice};
pub use safepoint::{
    SafepointKind, armed as gc_safepoints_armed, collect_on_request,
    current_size_threshold as gc_current_size_threshold, gc_safepoint_armed,
    startup_collect_if_requested,
};
pub use stw::{
    DEADLOCK_MESSAGE, abort_unborn_worker, block_quiescent, mark_thread_registered,
    park_at_safepoint as gc_park_point, preregister_worker_quiescent, thread_is_registered,
    wait_until, worker_started,
};
#[cfg(feature = "libffi")]
pub use stw::{foreign_call_quiescent, foreign_callback_mutator};

/// Test-only serialization for every unit test that touches the process-global
/// GC statics (candidate buffer, worker count, STW flags, cooldown). The
/// modules' tests run in parallel threads within one process; without a single
/// shared lock they interfere through those statics.
///
/// NOTE: this lock only serializes the GC modules' own tests. With `MUTSU_GC=on`
/// (the CI gc-stress job), *interpreter* unit tests in other modules also drive
/// the collector through VM safepoints and can steal buffered candidates or
/// react to a test's fake registered workers — so the stress job runs
/// `cargo test -- --test-threads=1`. A parallel `MUTSU_GC=on cargo test` is
/// expected to flake; that is test isolation, not a GC bug.
#[doc(hidden)]
pub mod test_support {
    use std::sync::{Mutex, MutexGuard, OnceLock};

    pub fn serial_lock() -> MutexGuard<'static, ()> {
        static L: OnceLock<Mutex<()>> = OnceLock::new();
        let g = L
            .get_or_init(|| Mutex::new(()))
            .lock()
            .unwrap_or_else(|e| e.into_inner());
        super::stw::test_reset();
        g
    }

    /// Register a scheduler host that runs blocking bodies inline, for the
    /// GC tests of this crate, which build no interpreter (the runtime's
    /// worker pool registers the real one). The first registration wins.
    pub fn install_inline_scheduler() {
        use crate::scheduler_host::{KeeperMark, SchedulerHost, Task};
        struct Inline;
        impl SchedulerHost for Inline {
            fn submit(&self, task: Task) {
                std::thread::spawn(task);
            }
            fn keeper_mark(&self) -> Option<KeeperMark> {
                None
            }
            fn defer_to_keeper(&self, _mark: &KeeperMark, f: Task) -> Result<(), Task> {
                Err(f)
            }
            fn defer_until_yield(&self, f: Task) -> Result<(), Task> {
                Err(f)
            }
            fn while_blocking(&self, f: &mut dyn FnMut()) {
                f();
            }
            fn poll_await(&self) {}
        }
        static INLINE: Inline = Inline;
        crate::scheduler_host::install(&INLINE);
    }
}
