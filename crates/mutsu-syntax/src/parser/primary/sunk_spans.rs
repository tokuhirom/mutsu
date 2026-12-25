//! Where the parts of a statement that share its sink context were written.
//!
//! `say 1 and 2` as a statement drops the `2`, and rakudo's worry about it
//! names that operand by its text and points at it. The tree keeps no range
//! for an operand, so the parser notes one here for each place the sink
//! distributes to: the right side of a short-circuit operator, the elements
//! of a comma list and the branches of a conditional. A statement under a
//! modifier (`1, 2 if $x`) also gets the range of what the modifier modifies.
//!
//! A note may come from an alternative the parser backed out of. The lookups
//! therefore ask for a range that begins or ends exactly where the part
//! must, and answer `None` when no note does.

use super::{ORIGINAL_SOURCE, statement_span};
use crate::ast::SrcSpan;

/// The notes of one source buffer.
#[derive(Default)]
pub(super) struct SunkSpans {
    /// The right operands of short-circuit operators.
    operands: Vec<SrcSpan>,
    /// List infixes, each with its right operand.
    infixes: Vec<SrcSpan>,
    /// The elements of comma lists.
    lists: Vec<Vec<SrcSpan>>,
    /// The branches of conditionals.
    branches: Vec<[SrcSpan; 2]>,
    /// What statement modifiers modify.
    modified: Vec<SrcSpan>,
}

/// Run `f` on the notes of the buffer being parsed.
// Cost: O(1) besides `f`.
fn with_notes<R>(f: impl FnOnce(&mut SunkSpans) -> R) -> Option<R> {
    let notes = ORIGINAL_SOURCE.with(|s| s.borrow().sunk_spans.clone())?;
    let mut notes = notes.borrow_mut();
    Some(f(&mut notes))
}

/// Note that a short-circuit operator's right operand runs from `start` up to
/// `end`.
// Cost: that of `statement_span`.
pub(in crate::parser) fn note_operand(start: &str, end: &str) {
    let span = statement_span(start, end);
    if span.is_some() {
        with_notes(|n| n.operands.push(span));
    }
}

/// Note that a list infix is written at `op` and its right operand runs up to
/// `end`.
// Cost: that of `statement_span`.
pub(in crate::parser) fn note_infix(op: &str, end: &str) {
    let span = statement_span(op, end);
    if span.is_some() {
        with_notes(|n| n.infixes.push(span));
    }
}

/// Note the elements of a comma list, each as the text it starts at and the
/// text after it.
// Cost: O(e) spans, e = elements.
pub(in crate::parser) fn note_list(elements: &[(&str, &str)]) {
    let spans: Vec<SrcSpan> = elements
        .iter()
        .map(|(start, end)| statement_span(start, end))
        .collect();
    if spans.iter().all(|span| span.is_some()) {
        with_notes(|n| n.lists.push(spans));
    }
}

/// Note the two branches of a conditional, each as [`note_list`] takes them.
// Cost: that of two `statement_span`s.
pub(in crate::parser) fn note_branches(then: (&str, &str), other: (&str, &str)) {
    let spans = [
        statement_span(then.0, then.1),
        statement_span(other.0, other.1),
    ];
    if spans.iter().all(|span| span.is_some()) {
        with_notes(|n| n.branches.push(spans));
    }
}

/// Note that a statement modifier at `end` modifies what starts at `start`.
// Cost: that of `statement_span`.
pub(in crate::parser) fn note_modified(start: &str, end: &str) {
    let span = statement_span(start, end);
    if span.is_some() {
        with_notes(|n| n.modified.push(span));
    }
}

/// The span of the right operand of the short-circuit operator that `whole`
/// applies: it ends where `whole` does, and the operands nested in it start
/// later.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn operand_in(whole: SrcSpan) -> Option<SrcSpan> {
    with_notes(|n| {
        n.operands
            .iter()
            .filter(|s| s.to == whole.to && s.from > whole.from)
            .min_by_key(|s| s.from)
            .copied()
    })
    .flatten()
}

/// Where the last list infix of `whole`, an application of one, is written:
/// the right operand ends where `whole` does, and the infixes nested in that
/// operand come later.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn last_infix_in(whole: SrcSpan) -> Option<u32> {
    with_notes(|n| {
        n.infixes
            .iter()
            .filter(|s| s.to == whole.to && s.from > whole.from)
            .map(|s| s.from)
            .min()
    })
    .flatten()
}

/// The span of the operand before the one at `next` in a chain of one
/// operator, which starts in `whole`.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn operand_before(whole: SrcSpan, next: SrcSpan) -> Option<SrcSpan> {
    with_notes(|n| {
        n.operands
            .iter()
            .filter(|s| s.from > whole.from && s.to < next.from)
            .max_by_key(|s| (s.to, std::cmp::Reverse(s.from)))
            .copied()
    })
    .flatten()
}

/// The spans of the elements of the outermost comma list in `whole`, which has
/// `len` elements when that is known: the list `whole` is, or the one a
/// declaration ends with.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn elements_in(whole: SrcSpan, len: Option<usize>) -> Option<Vec<SrcSpan>> {
    let bounds = |list: &Vec<SrcSpan>| Some((list.first()?.from, list.last()?.to));
    with_notes(|n| {
        n.lists
            .iter()
            .filter(|list| len.is_none_or(|len| list.len() == len))
            .filter_map(|list| Some((bounds(list)?, list)))
            .filter(|((from, to), _)| *from >= whole.from && *to <= whole.to)
            .max_by_key(|((from, to), _)| (*to, std::cmp::Reverse(*from)))
            .map(|(_, list)| list.clone())
    })
    .flatten()
}

/// The spans of the `len` elements of the list that is the right operand of
/// the word operator `whole` applies, where the operator stands in one item of
/// a comma list: `say 1 and 2, 3` drops the `2, 3`.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn operand_elements_in(whole: SrcSpan, len: usize) -> Option<Vec<SrcSpan>> {
    let mut spans = elements_in(whole, None)?;
    let mut value = spans.split_off(spans.len().checked_sub(len)?);
    let first = value.first_mut()?;
    *first = operand_in(*first)?;
    Some(value)
}

/// The spans of the branches of the conditional that `whole` is.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn branches_in(whole: SrcSpan) -> Option<[SrcSpan; 2]> {
    with_notes(|n| {
        n.branches
            .iter()
            .filter(|[then, other]| other.to == whole.to && then.from > whole.from)
            .min_by_key(|[then, _]| then.from)
            .copied()
    })
    .flatten()
}

/// What the modifier of the statement `whole` modifies.
// Cost: O(n), n = notes of the buffer.
pub(in crate::parser) fn modified_in(whole: SrcSpan) -> Option<SrcSpan> {
    with_notes(|n| {
        n.modified
            .iter()
            .find(|s| s.from == whole.from && s.to < whole.to)
            .copied()
    })
    .flatten()
}
