//! The readonly marks a `CATCH` handler run inline at a deeper throw site sees.

use super::*;

/// The readonly state of the frames above a `CATCH` region while its handler
/// runs on top of them.
pub(super) struct HandlerReadonlyState {
    vars: ReadonlySet,
    /// The journal entries made since the region was entered.
    thrower: Vec<ReadonlyUndo>,
    installing_journal: usize,
    frames: u32,
}

impl crate::runtime::lexical_state::LexicalState {
    /// Swap in the readonly marks of the frame that installed a `CATCH`
    /// region, for running its handler inline at a deeper throw site
    /// (ADR-0072). The frames between the region and the throw are still on
    /// the stack, and their parameters' marks are journaled above
    /// `installing_journal`: left in place, the thrower's `Str $reason`
    /// parameter made the handler's own `my $reason = .reason` read-only (Red's
    /// `red-compile`). The marks are rebuilt by undoing, on a copy, every
    /// journal entry made since the region was entered; the caller restores
    /// the live state with [`Self::leave_handler_readonly_state`] after the handler.
    ///
    /// The journal below the region stays where it is: the regions around this
    /// one recorded their places in it, and an exception that the handler
    /// throws reaches them through this function again (#26116).
    ///
    /// `None` when nothing was journaled since the region was entered (a throw
    /// in the installing frame, or through calls that marked nothing).
    // Cost: O(1) when nothing was journaled; otherwise O(r + j), r = readonly
    // names live on the stack (the copy), j = journal entries above the mark.
    pub(super) fn enter_handler_readonly_state(
        &mut self,
        installing_journal: usize,
    ) -> Option<HandlerReadonlyState> {
        let mut journal = self.readonly_undo.borrow_mut();
        if journal.len() <= installing_journal {
            return None;
        }
        let thrower = journal.split_off(installing_journal);
        let frames = self.readonly_frames.get();
        let mut vars = self.readonly_vars.borrow_mut();
        let saved = vars.clone();
        for entry in thrower.iter().rev() {
            match entry {
                ReadonlyUndo::Marked(sym) => {
                    vars.remove(sym);
                }
                ReadonlyUndo::Unmarked(sym, kind) | ReadonlyUndo::Rekinded(sym, kind) => {
                    vars.insert(*sym, *kind);
                }
                ReadonlyUndo::Scope => {
                    self.readonly_frames
                        .set(self.readonly_frames.get().saturating_sub(1));
                }
            }
        }
        Some(HandlerReadonlyState {
            vars: saved,
            thrower,
            installing_journal,
            frames,
        })
    }

    /// Put back the state [`Self::enter_handler_readonly_state`] swapped out.
    // Cost: O(j), j = journal entries of the frames above the region.
    pub(super) fn leave_handler_readonly_state(&mut self, saved: HandlerReadonlyState) {
        *self.readonly_vars.borrow_mut() = saved.vars;
        let mut journal = self.readonly_undo.borrow_mut();
        journal.truncate(saved.installing_journal);
        journal.extend(saved.thrower);
        self.readonly_frames.set(saved.frames);
    }
}
