//! Worries an operator's parser notices whose verdict rakudo leaves to the
//! CHECK phase: `use fatal` and `no worries` count for the whole scope they
//! are in, wherever in it the worry is.
//!
//! They wait here until the unit has parsed (`unit_passes`), because an
//! attempt of the parser that is read again notes the same place again.

use std::cell::RefCell;

use super::fatal_worries::{Kind, Worry};

thread_local! {
    static NOTED: RefCell<Vec<(Option<String>, Worry)>> = const { RefCell::new(Vec::new()) };
}

/// Note `message`, a worry of `kind` about the construct at `start`. `false` when the place is
/// not one of the unit's text, and the worry stays the caller's.
// Cost: O(1) plus the line lookup.
pub(super) fn note(start: &str, message: String, kind: Kind) -> bool {
    let at = super::primary::source_span(start, start).from;
    if at == u32::MAX {
        return false;
    }
    let worry = Worry {
        message,
        line: super::primary::current_line_number(start),
        at,
        kind,
    };
    let file = super::stmt::simple::parser_source_file();
    NOTED.with(|noted| noted.borrow_mut().push((file, worry)));
    true
}

/// The worries of the unit that has just parsed, in source order. A unit
/// parsed while another is under way leaves that one's worries alone.
// Cost: O(n log n), n = worries noted.
pub(super) fn take() -> Vec<Worry> {
    let noted = NOTED.with(|noted| std::mem::take(&mut *noted.borrow_mut()));
    if noted.is_empty() {
        return Vec::new();
    }
    let file = super::stmt::simple::parser_source_file();
    let (own, others): (Vec<_>, Vec<_>) = noted.into_iter().partition(|(f, _)| *f == file);
    NOTED.with(|noted| *noted.borrow_mut() = others);
    let mut own: Vec<Worry> = own.into_iter().map(|(_, worry)| worry).collect();
    own.sort_by_key(|worry| worry.at);
    own.dedup_by(|a, b| a.at == b.at && a.message == b.message);
    own
}
