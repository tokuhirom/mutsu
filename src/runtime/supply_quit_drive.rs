//! Propagating a live supplier's quit through derived supply stages.
//!
//! `done` already walks transform outputs one stage at a time. A source quit
//! needs the same walk so each derived supplier can run its own QUIT phasers
//! and callbacks before the next stage is reached. If a stage handles the
//! quit, its done callbacks own completion and its downstream stages are left
//! to that existing done path.

use super::*;
use crate::runtime::native_methods::{
    close_all_supplier_taps, close_supplier_channel_taps,
    flush_supplier_line_taps, flush_supplier_words_taps,
    get_direct_transform_output_supplier_ids, supplier_reset,
    supplier_status, supplier_quit, take_supplier_done_callbacks,
    take_supplier_quit_callbacks_via_group, take_supplier_tail_results,
    take_supplier_whenever_quit_callbacks,
};
use crate::runtime::native_methods::supplier_serialize_group;
use crate::runtime::native_supply_methods::QuitOutcome;
use crate::runtime::supply_setup_queue::{SetupEvent, wait_for_running_handler};

thread_local! {
    /// The quits this thread is inside of, and whether the exception on its
    /// way out of them has left a `whenever` of a supply block already.
    static QUIT_WAY_OUT: std::cell::Cell<(u32, bool)> = const { std::cell::Cell::new((0, false)) };
}

/// Marks one quit in progress on this thread; the outermost one forgets the
/// exception that left it.
pub(in crate::runtime) struct QuitInProgress;

impl QuitInProgress {
    // Cost: O(1).
    pub(in crate::runtime) fn enter() -> Self {
        QUIT_WAY_OUT.with(|way| {
            let (depth, left) = way.get();
            way.set((depth + 1, left));
        });
        Self
    }

    /// The quit handler of a supply block's `whenever` answered `result`. An
    /// exception leaves one such handler, but not a second: rakudo's block
    /// catches what its `quit` handler throws and calls it once more, and a
    /// block listening to that block has quit by then and does nothing.
    // Cost: O(1).
    pub(in crate::runtime) fn leave_whenever(
        result: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        result.or_else(|err| {
            QUIT_WAY_OUT.with(|way| {
                let (depth, left) = way.get();
                way.set((depth, !left));
                if left { Ok(()) } else { Err(err) }
            })
        })
    }
}

impl Drop for QuitInProgress {
    fn drop(&mut self) {
        QUIT_WAY_OUT.with(|way| {
            let (depth, left) = way.get();
            way.set((depth - 1, left && depth > 1));
        });
    }
}

impl Interpreter {
    /// Propagate an already-published source quit to each derived transform.
    /// The source itself was marked quit by its `Supplier.quit` caller.
    // Cost: O(t + d), t = taps on each visited supplier, d = derived stages.
    pub(in crate::runtime) fn propagate_supplier_quit(
        &mut self,
        supplier_id: u64,
        reason: Value,
    ) -> Result<(), RuntimeError> {
        // A block's `whenever` hears of the quit when the handler that is
        // running has returned. A block's own emitter, which is its own group
        // once a `share`d block is tapped, is no such source: its quit comes
        // from that handler, and the block has ended by the time that returns.
        let block = supplier_serialize_group(supplier_id);
        if let Some(emitter_id) = block.filter(|id| *id != supplier_id) {
            let event = SetupEvent::SourceQuit {
                supplier_id,
                reason: reason.clone(),
            };
            if wait_for_running_handler(emitter_id, event).is_ok() {
                return Ok(());
            }
        }
        self.run_block_handler(block, |interp| interp.propagate_marked_quit(supplier_id, reason, true))
    }

    /// Propagate a quit that waited for its turn. The source's own `quit` has
    /// returned, and reset the state it left, since.
    // Cost: O(t + d), t = taps on each visited supplier, d = derived stages.
    pub(in crate::runtime) fn propagate_late_quit(
        &mut self,
        supplier_id: u64,
        reason: Value,
    ) -> Result<(), RuntimeError> {
        self.run_block_handler(supplier_serialize_group(supplier_id), |interp| {
            interp.propagate_marked_quit(supplier_id, reason, false)
        })
    }

    // Cost: O(t + d), t = taps on each visited supplier, d = derived stages.
    fn propagate_marked_quit(
        &mut self,
        supplier_id: u64,
        reason: Value,
        already_marked: bool,
    ) -> Result<(), RuntimeError> {
        let _quit = QuitInProgress::enter();
        let mut visited = Vec::new();
        self.propagate_supplier_quit_stage(supplier_id, reason, already_marked, &mut visited)
    }

    /// Finish one stage's quit protocol, then visit its immediate transform
    /// outputs if no QUIT phaser handled the reason.
    // Cost: O(t + d), t = taps on this supplier, d = downstream transform stages.
    fn propagate_supplier_quit_stage(
        &mut self,
        supplier_id: u64,
        reason: Value,
        already_marked: bool,
        visited: &mut Vec<u64>,
    ) -> Result<(), RuntimeError> {
        if visited.contains(&supplier_id) {
            return Ok(());
        }
        visited.push(supplier_id);
        if !already_marked {
            supplier_quit(supplier_id, reason.clone());
        }
        let (_, done, quit_reason) = supplier_status(supplier_id);
        let Some(reason) = quit_reason else {
            return Ok(());
        };
        if done {
            return Ok(());
        }
        let children = get_direct_transform_output_supplier_ids(supplier_id);
        close_supplier_channel_taps(supplier_id, Some(reason.clone()));
        for (downstream, emitted) in flush_supplier_line_taps(supplier_id) {
            self.handle_supply_forward(downstream, emitted)?;
        }
        for (downstream, emitted) in flush_supplier_words_taps(supplier_id) {
            self.handle_supply_forward(downstream, emitted)?;
        }
        // `tail` releases its buffer only on done. A quit discards those values
        // and still reaches the tail stage's own downstream supplier below.
        let _discarded_tail_values = take_supplier_tail_results(supplier_id);

        let mut thrown = None;
        let mut handled = false;
        let mut via_done = false;
        let mut passed_on = reason.clone();
        for phaser in take_supplier_whenever_quit_callbacks(supplier_id) {
            match self.run_whenever_quit_phaser(phaser, reason.clone())? {
                QuitOutcome::HandledViaDone => {
                    handled = true;
                    via_done = true;
                }
                QuitOutcome::Handled => handled = true,
                QuitOutcome::Unhandled(thrown) => passed_on = thrown,
            }
        }
        if handled {
            if via_done {
                let _ = take_supplier_done_callbacks(supplier_id);
            } else {
                for callback in take_supplier_done_callbacks(supplier_id) {
                    let _ = if crate::runtime::whenever_end::is_whenever_end(&callback) {
                        self.end_whenever_by_quit(&callback)
                    } else {
                        self.invoke_done_callback(callback).map(|_| ())
                    };
                }
            }
        } else {
            let (own, of_block) = take_supplier_quit_callbacks_via_group(supplier_id);
            let own_count = own.len();
            for (i, callback) in own.into_iter().chain(of_block).enumerate() {
                // A handler that throws -- the default one does -- ends the
                // delivery; the stage is still torn down before it leaves.
                let mut result = self.call_supply_quit_handler(callback, passed_on.clone());
                if i >= own_count {
                    result = QuitInProgress::leave_whenever(result);
                }
                if let Err(err) = result {
                    thrown = Some(err);
                    break;
                }
            }
            // The blocks listening to this supplier have quit, and so has the
            // block whose emitter it is.
            for callback in take_supplier_done_callbacks(supplier_id) {
                if self.quit_block_of_whenever(&callback)? {
                    continue;
                }
                // This supplier is a block's own emitter.
                if crate::runtime::whenever_end::completes_a_block(&callback) {
                    crate::runtime::native_methods::supplier_mark_block_closed(supplier_id);
                    self.run_supply_close_callbacks(supplier_id)?;
                    self.close_block_upstream(&callback)?;
                }
            }
        }
        close_all_supplier_taps(supplier_id);
        if !already_marked {
            supplier_reset(supplier_id);
        }
        if let Some(err) = thrown {
            return Err(err);
        }

        if !handled {
            for child in children {
                self.propagate_supplier_quit_stage(child, reason.clone(), false, visited)?;
            }
        }
        Ok(())
    }
}
