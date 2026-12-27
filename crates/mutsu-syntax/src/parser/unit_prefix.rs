//! The statements in front of the one a unit's parse failed at.
//!
//! rakudo judges a variable as it reads it: one that is declared nowhere is
//! reported even when a later statement does not parse, or runs a `BEGIN` that
//! dies (#25116). mutsu judges the variables of a finished unit, so a parse
//! that fails leaves what it finished here for its caller to judge.

use std::cell::RefCell;
use std::ops::{Deref, DerefMut};

use crate::ast::Stmt;

/// What a failed parse of a unit had finished.
#[derive(Default)]
pub struct Finished {
    pub stmts: Vec<Stmt>,
    /// Every statement of the unit parsed: the error is one of its checks, and
    /// can be about something ahead of any of them.
    pub whole_unit: bool,
}

thread_local! {
    static FINISHED: RefCell<Finished> = const {
        RefCell::new(Finished {
            stmts: Vec::new(),
            whole_unit: false,
        })
    };
}

/// The statements of a list while it is parsed. Dropped before [`Self::finish`]
/// (the parse failed), a unit's own list is kept for [`take`].
pub(in crate::parser) struct ParsedStatements {
    stmts: Vec<Stmt>,
    of_unit: bool,
}

impl ParsedStatements {
    /// An empty list; `of_unit` when it is the top level of a unit.
    // Cost: O(1).
    pub(in crate::parser) fn new(of_unit: bool) -> Self {
        ParsedStatements {
            stmts: Vec::new(),
            of_unit,
        }
    }

    /// The statements of a list that parsed.
    // Cost: O(1), and O(p) for a unit, p = statements an earlier unit left.
    pub(in crate::parser) fn finish(mut self) -> Vec<Stmt> {
        let stmts = std::mem::take(&mut self.stmts);
        if self.of_unit {
            take();
            self.of_unit = false;
        }
        stmts
    }
}

impl Deref for ParsedStatements {
    type Target = Vec<Stmt>;

    fn deref(&self) -> &Vec<Stmt> {
        &self.stmts
    }
}

impl DerefMut for ParsedStatements {
    fn deref_mut(&mut self) -> &mut Vec<Stmt> {
        &mut self.stmts
    }
}

impl Drop for ParsedStatements {
    fn drop(&mut self) {
        if self.of_unit {
            put(std::mem::take(&mut self.stmts), false);
        }
    }
}

/// Keeps `stmts`, which are the `whole_unit` or what is ahead of the error.
// Cost: O(1).
pub(crate) fn put(stmts: Vec<Stmt>, whole_unit: bool) {
    FINISHED.with(|finished| *finished.borrow_mut() = Finished { stmts, whole_unit });
}

impl Finished {
    /// The statements as the checks of a unit read them. Those of a unit with a
    /// name declared twice are refused as they are finished, which leaves them
    /// here again.
    // Cost: O(n), n = size of the statements.
    pub fn into_checked_form(self) -> Vec<Stmt> {
        crate::rakuast::frontend::finish_parse_time_statements(self.stmts)
            .unwrap_or_else(|_| take().stmts)
    }
}

/// What the unit parse that just failed on this thread had finished, for the
/// caller of that parse; empty after one that succeeded.
// Cost: O(1).
pub fn take() -> Finished {
    FINISHED.with(|finished| std::mem::take(&mut *finished.borrow_mut()))
}
