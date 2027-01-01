//! What an `our sub` that a thread registered holds, handed to the others.
//!
//! The routine registry is one for the process, and the cells an `our sub`
//! holds of the block around it (`LexSubLatestCells`) are kept per
//! interpreter: `module M { await start { my $z = 14; our sub f { $z } } }`
//! left the main thread a `f` without its `$z`. A thread files the cells here
//! too, and another one takes them over where it takes over the variables that
//! threads wrote (`sync_shared_vars_to_env`).

use super::*;
use crate::opcode::LexSubFreeAlias;
use crate::vm::vm_lexsub_aliases::LexSubOwner;
use std::sync::atomic::{AtomicU64, Ordering};

/// One free variable of an `our sub`.
#[derive(Clone)]
struct SharedCell {
    sub: Symbol,
    alias: LexSubFreeAlias,
    owner: LexSubOwner,
    cell: Value,
}

/// The table, one for the threads of a program.
#[derive(Default)]
pub(crate) struct LexSubThreadCells {
    /// Counts the stores; 0 until a thread registers such a sub.
    version: AtomicU64,
    cells: std::sync::RwLock<Vec<SharedCell>>,
}

impl Interpreter {
    /// File `cell`, which the `our sub` named `sub` holds for `a`, for the
    /// other threads: from a thread, and for a sub that one has filed before.
    // Cost: O(1) in a program without such a thread; else O(c), c = the
    // filed cells.
    pub(super) fn share_our_sub_cell(
        &mut self,
        sub: Symbol,
        a: &LexSubFreeAlias,
        owner: LexSubOwner,
        cell: &Value,
    ) {
        let shared = &self.lexicals.lexsub_thread_cells;
        let from_thread = self.io.is_thread_clone();
        if !from_thread && shared.version.load(Ordering::Acquire) == 0 {
            return;
        }
        let Ok(mut cells) = shared.cells.write() else {
            return;
        };
        let known = cells
            .iter()
            .position(|c| (c.sub, c.alias.var, c.owner) == (sub, a.var, owner));
        let entry = SharedCell {
            sub,
            alias: *a,
            owner,
            cell: cell.clone(),
        };
        match known {
            Some(at) => cells[at] = entry,
            None if from_thread => cells.push(entry),
            None => return,
        }
        shared.version.fetch_add(1, Ordering::Release);
    }

    /// Take over what the `our sub`s that other threads registered hold.
    // Cost: O(1) when nothing was filed since the last time; else O(c), c =
    // the filed cells.
    pub(crate) fn take_over_our_sub_cells(&mut self) {
        let shared = std::sync::Arc::clone(&self.lexicals.lexsub_thread_cells);
        if shared.version.load(Ordering::Acquire) == self.lexicals.lexsub_thread_cells_seen {
            return;
        }
        let (version, cells) = {
            let Ok(cells) = shared.cells.read() else {
                return;
            };
            (shared.version.load(Ordering::Acquire), cells.clone())
        };
        self.lexicals.lexsub_thread_cells_seen = version;
        for c in cells {
            crate::runtime::cow_table_mut(&mut self.lexicals.lexsub_latest_cells).bind(
                (c.sub, c.alias.var),
                c.owner,
                c.cell,
            );
            self.lexicals
                .note_lexsub_alias(c.sub, &c.alias, Some(c.owner));
        }
    }
}
