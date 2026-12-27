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
    /// The lists of the blocks the parse failed in, by where each starts: what
    /// each had finished.
    open: std::collections::BTreeMap<usize, Vec<Stmt>>,
}

thread_local! {
    static FINISHED: RefCell<Finished> = const {
        RefCell::new(Finished {
            stmts: Vec::new(),
            whole_unit: false,
            open: std::collections::BTreeMap::new(),
        })
    };
}

/// The statements of a list while it is parsed. Dropped before [`Self::finish`]
/// (the parse failed), the list is kept for [`take`].
pub(in crate::parser) struct ParsedStatements {
    stmts: Vec<Stmt>,
    home: Home,
}

/// Whose list it is.
#[derive(Clone, Copy)]
enum Home {
    /// The top level of a unit.
    Unit,
    /// A block of the unit, whose list starts at this offset.
    Block(usize),
    /// Text that is not the unit's own (code in a string), or a finished list.
    Elsewhere,
}

impl ParsedStatements {
    /// The empty list at `input`; `of_unit` when it is the top level of a unit.
    // Cost: O(1).
    pub(in crate::parser) fn new(input: &str, of_unit: bool) -> Self {
        let home = if of_unit {
            Home::Unit
        } else {
            crate::parser::primary::source_offset(input).map_or(Home::Elsewhere, Home::Block)
        };
        ParsedStatements {
            stmts: Vec::new(),
            home,
        }
    }

    /// Another statement of the list starts: a block of an earlier one that did
    /// not parse was no block, since that statement parsed.
    // Cost: O(1), and O(b) with b such blocks.
    pub(in crate::parser) fn next_statement(&self) {
        // An earlier reading of this list may have got further than this one.
        if !self.stmts.is_empty() {
            self.forget_blocks();
        }
    }

    /// Forgets the blocks in the text of this list that did not parse.
    // Cost: as `next_statement`.
    fn forget_blocks(&self) {
        let from = match self.home {
            Home::Unit => 0,
            Home::Block(at) => at,
            Home::Elsewhere => return,
        };
        FINISHED.with(|finished| {
            let mut finished = finished.borrow_mut();
            if !finished.open.is_empty() {
                drop(finished.open.split_off(&from));
            }
        });
    }

    /// The statements of a list that parsed.
    // Cost: O(1), and O(p) for a unit, p = statements an earlier unit left.
    pub(in crate::parser) fn finish(mut self) -> Vec<Stmt> {
        let stmts = std::mem::take(&mut self.stmts);
        if matches!(self.home, Home::Unit) {
            take();
        } else {
            self.forget_blocks();
        }
        self.home = Home::Elsewhere;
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
        let stmts = std::mem::take(&mut self.stmts);
        FINISHED.with(|finished| {
            let mut finished = finished.borrow_mut();
            match self.home {
                Home::Unit => {
                    finished.stmts = stmts;
                    finished.whole_unit = false;
                }
                Home::Block(at) => {
                    // A block that did not parse is read again as other things.
                    let kept = finished.open.entry(at).or_default();
                    if stmts.len() > kept.len() {
                        *kept = stmts;
                    }
                }
                Home::Elsewhere => {}
            }
        });
    }
}

/// Keeps `stmts`, which are the `whole_unit` or what is ahead of the error.
// Cost: O(1).
pub(crate) fn put(stmts: Vec<Stmt>, whole_unit: bool) {
    FINISHED.with(|finished| {
        *finished.borrow_mut() = Finished {
            stmts,
            whole_unit,
            ..Default::default()
        };
    });
}

/// A declaration of each variable that `text` writes.
// Cost: O(n), n = length of `text`.
fn declared_variables(text: &str) -> Vec<Stmt> {
    let is_part = |c: char| c.is_alphanumeric() || matches!(c, '_' | '-' | '\'');
    let mut names = std::collections::BTreeSet::new();
    for (at, _) in text.match_indices(['$', '@', '%', '&']) {
        let (sigil, rest) = text[at..].split_at(1);
        let rest = rest.strip_prefix(['!', '.', ':']).unwrap_or(rest);
        let end = rest.find(|c| !is_part(c)).unwrap_or(rest.len());
        let name = rest[..end].trim_end_matches(['-', '\'']);
        if !name.is_empty() {
            names.insert(if sigil == "$" {
                name.to_string()
            } else {
                [sigil, name].concat()
            });
        }
    }
    names
        .into_iter()
        .map(crate::ast::anon_state::implicit_decl)
        .collect()
}

impl Finished {
    /// The statements of the unit `source` with those of the blocks the parse
    /// failed in behind them, each block in the one around it; `None` when it
    /// failed in no block. The parameters of such a block are not known, so it
    /// declares each variable written between the start of the block around it
    /// and its own.
    // Cost: O(n + s), n = size of the statements ahead of the blocks, s =
    // length of `source`.
    pub fn with_open_blocks(&mut self, source: &str) -> Option<Finished> {
        let open = std::mem::take(&mut self.open);
        let starts: Vec<usize> = std::iter::once(0).chain(open.keys().copied()).collect();
        let mut inner: Option<Vec<Stmt>> = None;
        for ((at, stmts), around) in open.into_iter().zip(starts).rev() {
            let header = source.get(around..at).unwrap_or_default();
            let mut block = declared_variables(header);
            block.extend(stmts);
            block.extend(inner.map(Stmt::Block));
            inner = Some(block);
        }
        let mut stmts = self.stmts.clone();
        stmts.push(Stmt::Block(inner?));
        Some(Finished {
            stmts,
            ..Default::default()
        })
    }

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
