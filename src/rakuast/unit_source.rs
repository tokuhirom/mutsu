//! The source text a compilation unit's RakuAST origins index
//! (ADR-10723 §4, "Source positions").
//!
//! A node's `RakuAST::Origin` is `{ from, to }`, character offsets into the
//! unit's source, as in Rakudo. The source is held once per unit as a
//! `RakuAST::Origin::Source` instance that every origin of the unit shares, with
//! a line-start index so `Source.original-line($pos)` is a binary search. The
//! parser records byte ranges ([`crate::ast::SrcSpan`]); the conversion turns
//! them into character offsets here.

use std::cell::RefCell;
use std::rc::Rc;

use crate::ast::SrcSpan;
use crate::symbol::Symbol;
use super::Item;

/// The attributes of an `Origin::Source` instance.
pub(crate) const ORIG_ATTR: &str = "orig";
/// The `Origin::Source` attribute naming the unit (`original-file`).
pub(crate) const ORIGINAL_FILE_ATTR: &str = "original-file";
pub(crate) const LINE_STARTS_ATTR: &str = "line-starts";

/// The hidden attribute of an `Origin` instance that holds the line its node
/// began on: what lowering turns back into a line marker.
pub(crate) const LINE_ATTR: &str = "line";

/// The hidden attribute of an `Origin` instance that marks a statement-level
/// origin, rakudo's `Origin.is-key` (what `Node.dump` prints as `𝄞`).
pub(crate) const KEY_ATTR: &str = "key";

/// One unit's source as the conversion sees it.
pub(super) struct UnitSource {
    /// The shared `RakuAST::Origin::Source` instance (none with no runtime
    /// to make one).
    source: Option<Item>,
    /// Character offset of the first character of each line, ascending.
    line_starts: Vec<i64>,
    /// Byte offset of each character, when the text is not pure ASCII (a byte
    /// offset is then not a character offset). Empty for ASCII text.
    char_starts: Vec<u32>,
    /// Characters in the text.
    chars: i64,
    /// The text itself, for the positions that are found in it (the inside
    /// of a quote's delimiters).
    text: Rc<str>,
}

thread_local! {
    static CURRENT: RefCell<Option<Rc<UnitSource>>> = const { RefCell::new(None) };
}

/// While alive, `text` is the source the conversion's origins index.
pub(super) struct Scope {
    previous: Option<Rc<UnitSource>>,
}

impl Scope {
    /// Install `text`, the unit named `file` (`EVAL_3` for a `Str.AST`), as
    /// the current unit's source: its `Origin::Source.original-file`.
    // Cost: O(n), n = length of `text`.
    pub(super) fn enter_file(text: &str, file: Option<&str>) -> Scope {
        let mut unit = UnitSource::new(text);
        if let Some(file) = file {
            unit.source = source_instance(text, &unit.line_starts, Some(file));
        }
        let unit = Rc::new(unit);
        let previous = CURRENT.with(|c| c.replace(Some(unit)));
        Scope { previous }
    }
}

impl Drop for Scope {
    fn drop(&mut self) {
        CURRENT.with(|c| *c.borrow_mut() = self.previous.take());
    }
}

/// The unit's shared `RakuAST::Origin::Source` instance, named `file` when
/// one is given; none with no runtime to make it.
// Cost: O(l), l = lines of the unit.
fn source_instance(text: &str, line_starts: &[i64], file: Option<&str>) -> Option<Item> {
    let mut attrs = vec![
        (ORIG_ATTR.to_string(), Item::str_from(text)),
        (
            LINE_STARTS_ATTR.to_string(),
            Item::array(line_starts.iter().map(|n| Item::int(*n)).collect()),
        ),
    ];
    if let Some(file) = file {
        attrs.push((ORIGINAL_FILE_ATTR.to_string(), Item::str_from(file)));
    }
    Item::make_instance(Symbol::intern("RakuAST::Origin::Source"), attrs)
}

impl UnitSource {
    // Cost: O(n), n = length of `text`.
    fn new(text: &str) -> UnitSource {
        // Offsets count graphemes, as Rakudo's do: `\r\n` is one character,
        // and so is a letter with its combining marks.
        let ascii = text.is_ascii() && !text.contains('\r');
        let mut line_starts = vec![0i64];
        let mut char_starts = Vec::new();
        let mut chars = 0i64;
        if ascii {
            for byte in text.bytes() {
                chars += 1;
                if matches!(byte, b'\n' | 0x0B | 0x0C) {
                    line_starts.push(chars);
                }
            }
        } else {
            use crate::grapheme_break::UnicodeSegmentation;
            for (byte, grapheme) in text.grapheme_indices(true) {
                char_starts.push(u32::try_from(byte).unwrap_or(u32::MAX));
                chars += 1;
                let mut scalars = grapheme.chars();
                let single_break = matches!(
                    (scalars.next(), scalars.next()),
                    (Some(c), None) if crate::str_scan::is_line_break(c)
                );
                if single_break || grapheme == "\r\n" {
                    line_starts.push(chars);
                }
            }
        }
        UnitSource {
            source: source_instance(text, &line_starts, None),
            line_starts,
            char_starts,
            chars,
            text: Rc::from(text),
        }
    }

    /// The character offset of byte offset `byte`.
    // Cost: O(1) for ASCII text, O(log n) otherwise, n = characters.
    fn char_of(&self, byte: u32) -> i64 {
        if self.char_starts.is_empty() {
            return i64::from(byte).min(self.chars);
        }
        self.char_starts.partition_point(|&start| start < byte) as i64
    }

    /// The character offset where 1-based `line` begins.
    // Cost: O(1).
    fn line_start(&self, line: i64) -> i64 {
        usize::try_from(line - 1)
            .ok()
            .and_then(|at| self.line_starts.get(at))
            .copied()
            .unwrap_or(self.chars)
    }
}

/// The `RakuAST::Origin` of a statement that began on `line` and occupies
/// `span`. Without a unit source (a frontend round trip that never asks for the
/// origin) or without a recorded span, the range collapses to the start of the
/// line, so the line stays right and nothing is invented.
// Cost: O(1) for ASCII text, O(log n) otherwise, n = characters of the unit.
pub(super) fn origin_value(line: i64, span: SrcSpan) -> Option<Item> {
    let unit = CURRENT.with(|c| c.borrow().clone());
    let mut attrs = Vec::with_capacity(5);
    attrs.push((LINE_ATTR.to_string(), Item::int(line)));
    attrs.push((KEY_ATTR.to_string(), Item::TRUE));
    match unit {
        Some(unit) => {
            let (from, to) = if span.is_some() {
                (unit.char_of(span.from), unit.char_of(span.to))
            } else {
                let at = unit.line_start(line);
                (at, at)
            };
            attrs.push(("from".to_string(), Item::int(from)));
            attrs.push(("to".to_string(), Item::int(to)));
            if let Some(source) = &unit.source {
                attrs.push(("source".to_string(), source.clone()));
            }
        }
        None => {
            attrs.push(("from".to_string(), Item::int(line)));
            attrs.push(("to".to_string(), Item::int(line)));
        }
    }
    Item::make_instance(Symbol::intern("RakuAST::Origin"), attrs)
}

/// The `RakuAST::Origin` of a node below the statement level that occupies
/// `span`, when the unit's source is known: such a node's origin is only ever
/// read through `.origin`, and a round trip that has no source never asks.
// Cost: O(log n), n = lines (plus characters for non-ASCII text) of the unit.
pub(super) fn span_origin_value(span: SrcSpan) -> Option<Item> {
    span_origin(span, false)
}

/// [`span_origin_value`] that also says whether the origin is a key
/// (statement-level) one.
// Cost: O(log n), n = lines (plus characters for non-ASCII text) of the unit.
pub(super) fn span_origin(span: SrcSpan, key: bool) -> Option<Item> {
    if !span.is_some() {
        return None;
    }
    let unit = CURRENT.with(|c| c.borrow().clone())?;
    let from = unit.char_of(span.from);
    let to = unit.char_of(span.to);
    let line = unit.line_starts.partition_point(|&start| start <= from) as i64;
    let mut attrs = Vec::with_capacity(5);
    attrs.push((LINE_ATTR.to_string(), Item::int(line)));
    attrs.push(("from".to_string(), Item::int(from)));
    attrs.push(("to".to_string(), Item::int(to)));
    if let Some(source) = &unit.source {
        attrs.push(("source".to_string(), source.clone()));
    }
    if key {
        attrs.push((KEY_ATTR.to_string(), Item::TRUE));
    }
    Item::make_instance(Symbol::intern("RakuAST::Origin"), attrs)
}

/// Call `f` with the text of the current unit's source that `span` occupies,
/// when the unit's source is known and holds the span.
// Cost: O(1) plus `f`.
pub(super) fn with_text<R>(span: SrcSpan, f: impl FnOnce(&str) -> Option<R>) -> Option<R> {
    if !span.is_some() {
        return None;
    }
    let unit = CURRENT.with(|c| c.borrow().clone())?;
    f(unit.text.get(span.from as usize..span.to as usize)?)
}

/// Run `f` on the current unit's source from byte `at` to its end.
// Cost: O(1) plus `f`.
pub(super) fn with_text_from<R>(at: usize, f: impl FnOnce(&str) -> Option<R>) -> Option<R> {
    let unit = CURRENT.with(|c| c.borrow().clone())?;
    f(unit.text.get(at..)?)
}

/// The byte offset of character offset `char` in the current unit's source,
/// when the unit's source is known.
// Cost: O(1).
pub(super) fn byte_of(char: i64) -> Option<u32> {
    let unit = CURRENT.with(|c| c.borrow().clone())?;
    let at = usize::try_from(char).ok()?;
    if unit.char_starts.is_empty() {
        return u32::try_from(at).ok().filter(|_| char <= unit.chars);
    }
    match unit.char_starts.get(at) {
        Some(byte) => Some(*byte),
        None if char == unit.chars => u32::try_from(unit.text.len()).ok(),
        None => None,
    }
}
