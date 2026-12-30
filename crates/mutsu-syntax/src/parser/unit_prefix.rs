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
    open: std::collections::BTreeMap<usize, OpenBlock>,
    /// Where the statement of the unit starts that did not parse.
    failed_at: Option<usize>,
}

/// A block the parse failed in: the statements it had finished, and where the
/// next one starts.
#[derive(Default)]
struct OpenBlock {
    stmts: Vec<Stmt>,
    failed_at: Option<usize>,
}

thread_local! {
    static FINISHED: RefCell<Finished> = const {
        RefCell::new(Finished {
            stmts: Vec::new(),
            whole_unit: false,
            open: std::collections::BTreeMap::new(),
            failed_at: None,
        })
    };
}

/// The statements of a list while it is parsed. Dropped before [`Self::finish`]
/// (the parse failed), the list is kept for [`take`].
pub(in crate::parser) struct ParsedStatements {
    stmts: Vec<Stmt>,
    home: Home,
    /// Where the statement being parsed starts.
    at: Option<usize>,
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
            at: None,
        }
    }

    /// Another statement of the list starts at `rest`: a block of an earlier one that did
    /// not parse was no block, since that statement parsed.
    // Cost: O(1), and O(b) with b such blocks.
    pub(in crate::parser) fn next_statement(&mut self, rest: &str) {
        self.at = match self.home {
            Home::Elsewhere => None,
            _ => crate::parser::primary::source_offset(rest),
        };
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
                    finished.failed_at = self.at;
                }
                Home::Block(at) => {
                    // A block that did not parse is read again as other things.
                    let kept = finished.open.entry(at).or_default();
                    if kept.failed_at.is_none() || stmts.len() > kept.stmts.len() {
                        *kept = OpenBlock {
                            stmts,
                            failed_at: self.at,
                        };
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

/// The variable whose subscript or argument list opens at the byte `opener` of
/// `text`, with all of its postfixes; empty for a bracket that is a term.
// Cost: O(l), l = length of the postfixes.
fn subscripted(text: &str, opener: usize) -> &str {
    let mut depth = 0usize;
    let start = text[..opener].char_indices().rev().find(|(_, c)| match c {
        ')' | ']' | '}' => {
            depth += 1;
            false
        }
        '(' | '[' | '{' if depth > 0 => {
            depth -= 1;
            false
        }
        '(' | '[' | '{' | ',' | ';' => depth == 0,
        c => depth == 0 && c.is_whitespace(),
    });
    &text[start.map_or(0, |(at, c)| at + c.len_utf8())..opener]
}

/// How many brackets [`unfinished_statement`] closes at most.
const MOST_OPEN_BRACKETS: usize = 64;

/// The statement at the byte `start` of `source`, whose parse failed at `end`,
/// as far as it goes there: with a term where one is missing, and its brackets
/// closed. `None` when that does not parse, or would load a module, and for a
/// declaration of a routine or in brackets, whose names are its own. A variable
/// is judged behind its postfixes: one whose subscript is open is declared.
// Cost: O(l) and up to three parses of it, l = length of the statement;
// O(l * b) with b <= `MOST_OPEN_BRACKETS` brackets open at once.
fn unfinished_statement(source: &str, start: usize, end: usize) -> Option<Vec<Stmt>> {
    let text = source.get(start..end)?.trim_end();
    // Behind anything else, a keyword was read as a statement of its own.
    let ahead = source[..start].trim_end();
    let starts = ahead.is_empty() || ahead.ends_with([';', '{', '}']);
    if !starts && !text.trim_start().starts_with(';') {
        return None;
    }
    let refused = |word: &str| {
        let loads = ["use", "need", "require", "import", "no"];
        let routines = [
            "sub",
            "multi",
            "proto",
            "only",
            "method",
            "submethod",
            "token",
            "rule",
            "regex",
        ];
        loads.contains(&word) || routines.contains(&word)
    };
    if text.trim_start().is_empty() || text.split_whitespace().any(refused) {
        return None;
    }
    let mut open: Vec<(usize, char)> = Vec::new();
    for (at, c) in text.char_indices() {
        match c {
            '(' => open.push((at, ')')),
            '[' => open.push((at, ']')),
            '{' => open.push((at, '}')),
            ')' | ']' | '}' if open.last().is_some_and(|(_, closer)| *closer == c) => {
                open.pop();
            }
            _ => {}
        }
    }
    // `my ($x, $y`
    let declares = |(at, _): &(usize, char)| {
        let word = text[..*at].split_whitespace().next_back();
        matches!(word, Some("my" | "our" | "state" | "has" | "anon"))
    };
    if open.iter().any(declares) {
        return None;
    }
    // Each parse takes longer with every bracket that is open around a term.
    if open.len() > MOST_OPEN_BRACKETS {
        return None;
    }
    let closers: String = open.iter().rev().map(|(_, closer)| closer).collect();
    let parsed = [" 0", "", " {}"].into_iter().find_map(|missing| {
        let completed = [text, missing, &closers].concat();
        let (stmts, _) = super::parse_nested_block_fragment(&completed, Some(start)).ok()?;
        Some(stmts)
    });
    // A parse that fails leaves its own statements.
    take();
    let mut stmts: Vec<Stmt> = open
        .iter()
        .flat_map(|(at, _)| declared_variables(subscripted(text, *at)))
        .collect();
    stmts.extend(parsed?);
    Some(stmts)
}

impl Finished {
    /// The statements of the unit `source` with those of the blocks the parse
    /// failed in behind them, each block in the one around it, and what the
    /// innermost of them has of the statement that failed at the byte
    /// `failed`. `None` when that is nothing. The parameters of such a block
    /// are not known, so it declares each variable written between the start
    /// of the block around it and its own.
    // Cost: O(n + s), n = size of the statements ahead of the blocks, s =
    // length of `source`, plus those of `unfinished_statement`
    // for each block.
    pub fn with_open_blocks(&mut self, source: &str, failed: Option<usize>) -> Option<Finished> {
        let open = std::mem::take(&mut self.open);
        let innermost = match open.last_key_value() {
            Some((_, block)) => block.failed_at,
            None => self.failed_at,
        };
        let read = |start: Option<usize>, end: Option<usize>| {
            start
                .zip(end)
                .and_then(|(start, end)| unfinished_statement(source, start, end))
                .unwrap_or_default()
        };
        let unfinished = read(innermost, failed);
        if open.is_empty() && unfinished.is_empty() {
            return None;
        }
        let starts: Vec<usize> = std::iter::once(0).chain(open.keys().copied()).collect();
        // The statement around each block, up to the block.
        let mut around_block = vec![self.failed_at];
        around_block.extend(open.values().map(|block| block.failed_at));
        let mut inner = unfinished;
        for ((at, finished), (around, header_at)) in open
            .into_iter()
            .zip(starts.into_iter().zip(around_block))
            .rev()
        {
            let header = source.get(around..at).unwrap_or_default();
            let mut block = declared_variables(header);
            block.extend(finished.stmts);
            block.append(&mut inner);
            inner = read(header_at, Some(at));
            inner.push(Stmt::Block(block));
        }
        let mut stmts = self.stmts.clone();
        stmts.append(&mut inner);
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
