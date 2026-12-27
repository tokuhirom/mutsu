//! Validated slices of the source buffer currently returned by the parser.

use super::{LEAKED_REGIONS, LeakedRegion, newline_index};
use crate::parser::expr::consumed_span;
use std::cell::RefCell;
use std::rc::Rc;

/// Register a permanently allocated heredoc buffer and its source-line jump.
/// The two source slices identify where each half was copied from.
pub(in crate::parser) fn register_leaked_region_with_jump(
    leaked: &'static str,
    jump_offset: usize,
    line_before_jump: i64,
    line_after_jump: i64,
    before_src: &str,
    after_src: &str,
) {
    let newlines = newline_index(leaked);
    LEAKED_REGIONS.with(|r| {
        r.borrow_mut().push(LeakedRegion {
            source: leaked,
            ptr: leaked.as_ptr() as usize,
            len: leaked.len(),
            jump_offset,
            line_before_jump,
            line_after_jump,
            newlines,
            before_src: before_src.as_ptr() as usize,
            after_src: after_src.as_ptr() as usize,
        });
    });
}

pub(in crate::parser) struct SourceTail<'a> {
    source: &'a str,
    offset: usize,
    end: usize,
}

impl<'a> SourceTail<'a> {
    pub(in crate::parser) fn before(&self) -> &'a str {
        &self.source[..self.offset]
    }

    pub(in crate::parser) fn restore_from(&self, start: usize) -> Option<&'a str> {
        (start <= self.offset)
            .then(|| self.source.get(start..self.end))
            .flatten()
    }
}

/// Find the actual buffer containing the returned remainder. Heredoc parsing
/// rewrites source, so subtracting lengths from the original input is invalid.
// Cost: O(h), h = registered heredoc buffers; O(1) for an unchanged buffer.
pub(in crate::parser) fn source_tail<'a>(input: &'a str, rest: &str) -> Option<SourceTail<'a>> {
    if let Some(consumed) = consumed_span(input, rest) {
        return Some(SourceTail {
            source: input,
            offset: consumed.len(),
            end: input.len(),
        });
    }
    LEAKED_REGIONS.with(|regions| {
        regions.borrow().iter().rev().find_map(|region| {
            let offset = (rest.as_ptr() as usize).checked_sub(region.ptr)?;
            let end = offset.checked_add(rest.len())?;
            region.source.get(..offset)?;
            region.source.get(offset..end)?;
            Some(SourceTail {
                source: region.source,
                offset,
                end,
            })
        })
    })
}

thread_local! {
    /// The texts of the unit's heredocs parsed so far.
    static HEREDOC_BODIES: RefCell<Vec<Rc<str>>> = const { RefCell::new(Vec::new()) };
}

/// Records the text of a parsed heredoc.
// Cost: O(|text|).
pub(in crate::parser) fn note_heredoc_body(text: &str) {
    HEREDOC_BODIES.with(|bodies| bodies.borrow_mut().push(Rc::from(text)));
}

/// Whether `text` is that of a heredoc of the unit.
// Cost: O(h), h = heredocs parsed so far, plus one comparison.
pub(in crate::parser) fn is_heredoc_body(text: &str) -> bool {
    HEREDOC_BODIES.with(|bodies| bodies.borrow().iter().any(|body| **body == *text))
}

/// Takes the recorded heredoc texts, leaving `with` in their place.
// Cost: O(1).
pub(super) fn swap_heredoc_bodies(with: Vec<Rc<str>>) -> Vec<Rc<str>> {
    HEREDOC_BODIES.with(|bodies| bodies.replace(with))
}

/// The recorded heredoc texts.
// Cost: O(h), h = heredocs parsed so far.
pub(super) fn heredoc_bodies() -> Vec<Rc<str>> {
    HEREDOC_BODIES.with(|bodies| bodies.borrow().clone())
}

/// The per-unit state of this module, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(super) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&HEREDOC_BODIES, Vec::new());
}

/// What is left at `rest` of the line of a heredoc marker between `input` and
/// `rest`; `None` when there is no marker between them or its line has ended.
// Cost: O(1) without a heredoc between them; else O(h + n), h = registered
// heredoc buffers, n = length of the result.
pub(in crate::parser) fn marker_line_left(input: &str, rest: &str) -> Option<String> {
    if consumed_span(input, rest).is_some() {
        return None;
    }
    LEAKED_REGIONS.with(|regions| {
        regions.borrow().iter().rev().find_map(|region| {
            let offset = (rest.as_ptr() as usize).checked_sub(region.ptr)?;
            let end = offset.checked_add(rest.len())?;
            region.source.get(offset..end)?;
            region
                .source
                .get(offset..region.jump_offset.checked_sub(1)?)
                .map(str::to_string)
        })
    })
}

/// Where the code from `start` to `end` ends on the line of a heredoc marker
/// when only white space follows it before `end`, which is behind the body of
/// that heredoc; `None` when the two are not so.
// Cost: O(h + w), h = registered heredoc buffers, w = the white space.
pub(super) fn end_on_marker_line(start: &str, end: &str) -> Option<&'static str> {
    LEAKED_REGIONS.with(|regions| {
        regions.borrow().iter().rev().find_map(|region| {
            let offset = |text: &str| {
                (text.as_ptr() as usize)
                    .checked_sub(region.ptr)
                    .filter(|at| at + text.len() <= region.len)
            };
            let (from, to) = (offset(start)?, offset(end)?);
            if from >= region.jump_offset || to < region.jump_offset {
                return None;
            }
            let blank = region.source.get(region.jump_offset..to)?.trim().is_empty();
            blank.then(|| region.source.get(region.jump_offset - 1..))?
        })
    })
}
