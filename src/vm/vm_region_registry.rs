//! The routine tables of a region that a lazy `gather` or a parked `await`
//! suspends in.
//!
//! A block, a branch, a loop body or a closure body that declares a `sub`
//! takes the routine registry back when it exits. A suspension leaves the
//! region without ending it, so the region's own tables are kept with the
//! suspended frame and installed again when the frame re-enters the region.
//! Declaring the subs again instead would give them the variables of the
//! moment, not the ones they closed over.

use super::*;
use crate::runtime::RoutineRegistrySnapshot;
use crate::value::SuspendedRegistry;

/// The `ip` that stands for a routine's whole body: no op has it.
const FRAME_REGION: usize = usize::MAX;

impl Interpreter {
    /// Enter the region of the op at `ip`, and answer what
    /// [`Self::close_routine_region`] takes back. `resuming` says that the
    /// region goes on from a suspension.
    // Cost: O(1); on a resume as `restore_routine_registry`.
    pub(super) fn open_routine_region(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        resuming: bool,
    ) -> RoutineRegistrySnapshot {
        let outer = self.snapshot_routine_registry();
        if !self.async_state.suspended_registries.is_empty() {
            self.reinstall_region_routines(code, ip, resuming);
        }
        outer
    }

    /// Leave the region of the op at `ip`: its declarations end here, and are
    /// kept for its resumption when it is only `suspended`.
    // Cost: as `restore_routine_registry`.
    pub(super) fn close_routine_region(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        outer: RoutineRegistrySnapshot,
        suspended: bool,
    ) {
        if suspended {
            self.keep_region_routines(code, ip);
        }
        self.restore_routine_registry(outer);
    }

    /// The frame of `code` is being parked: keep the subs its body declared.
    // Cost: O(1).
    pub(super) fn keep_frame_routines(&mut self, code: &CompiledCode) {
        if code.declares_inner_routines() {
            self.keep_region_routines(code, FRAME_REGION);
        }
    }

    /// The parked frame of `code` goes on: its body's subs are visible again.
    // Cost: O(1) when it declared none, else as `restore_routine_registry`.
    pub(super) fn reinstall_frame_routines(&mut self, code: &CompiledCode) {
        self.reinstall_region_routines(code, FRAME_REGION, true);
    }

    #[cold]
    fn keep_region_routines(&mut self, code: &CompiledCode, ip: usize) {
        let tables = std::sync::Arc::new(self.snapshot_routine_registry());
        self.async_state
            .suspended_registries
            .push(SuspendedRegistry {
                code: code.ops.as_ptr() as usize,
                ip,
                tables,
            });
    }

    #[cold]
    fn reinstall_region_routines(&mut self, code: &CompiledCode, ip: usize, resuming: bool) {
        let code = code.ops.as_ptr() as usize;
        let kept = &mut self.async_state.suspended_registries;
        let Some(at) = kept.iter().rposition(|k| k.code == code && k.ip == ip) else {
            return;
        };
        let tables = kept.remove(at).tables;
        if resuming && let Some(tables) = tables.downcast_ref::<RoutineRegistrySnapshot>() {
            self.restore_routine_registry(tables.clone());
        }
    }
}
