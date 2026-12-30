pub mod container;
// Re-exported so other parser subtrees (e.g. crate::parser::expr postfix
// parsing) can build the same X::Comp::FailGoal for unterminated brackets.
use crate::parser::fat_arrow::FatArrow;
pub(in crate::parser) use container::{
    Operands, sequence_from_first_seed, try_parse_sequence_list,
};
pub use container::{fail_goal_error, fail_goal_error_at};
pub use container::{lift_list_infix_in_arg_list, try_parse_sequence_arg_list};
pub use container::{spelled_subscript_index_expr, word_list_end};
// Exposed for declarator trait-argument sugar (`is TraitName<a b>`), which
// reuses the same `<...>` word-list parser as ordinary term position.
pub use container::angle_list;
pub(in crate::parser) mod ident;
pub(in crate::parser) mod misc;
pub use misc::{
    mark_anon_package_stmt, next_anon_class_name, next_anon_grammar_name, next_anon_role_name,
    prepend_does_header,
};
pub(in crate::parser) mod fragment_attempts;
mod hexfloat;
mod number;
mod plain_number;
pub use number::{decimal_literal_value, numeric_literal_value};
pub(in crate::parser) mod quote_adverbs;
pub mod regex;
pub(in crate::parser) mod source_regions;
pub(in crate::parser) mod span_text;
pub(in crate::parser) mod string;
pub(in crate::parser) mod sunk_spans;
pub(in crate::parser) mod trivia_runs;
pub mod var;
pub(in crate::parser) use source_regions::{register_leaked_region_with_jump, source_tail};

use super::memo::{MemoEntry, MemoKey, MemoStats, ParseMemo};
use super::parse_result::{BestError, PError, PResult};
use rustc_hash::FxHashMap as HashMap;
use std::cell::RefCell;

use crate::ast::Expr;

thread_local! {
    static PRIMARY_MEMO_TLS: RefCell<HashMap<MemoKey, MemoEntry<Expr>>> = RefCell::new(HashMap::default());
    static PRIMARY_MEMO_STATS_TLS: RefCell<MemoStats> = RefCell::new(MemoStats::default());
    /// Original source pointer, length and newline index, set at parse_program
    /// start for $?LINE computation.
    static ORIGINAL_SOURCE: RefCell<SourceOrigin> = const { RefCell::new(SourceOrigin::empty()) };
    /// Leaked string regions from heredoc parsing.
    /// Used to compute correct line numbers when the parser operates on leaked strings
    /// that are outside the original source buffer.
    static LEAKED_REGIONS: RefCell<Vec<LeakedRegion>> = const { RefCell::new(Vec::new()) };
    /// The [`SpanBase`] the next `set_original_source` adopts; see
    /// [`lend_span_base`].
    static PENDING_SPAN_BASE: std::cell::Cell<Option<SpanBase>> = const { std::cell::Cell::new(None) };
}

/// What the offsets into the source buffer being parsed are relative to, for
/// the source positions recorded on the tree (ADR-10723 §4).
#[derive(Clone, Copy)]
pub(in crate::parser) enum SpanBase {
    /// The buffer is the compilation unit's text.
    Unit,
    /// The buffer is a copy of the unit's text starting at this unit offset
    /// (the body of a regex code block).
    Copy(usize),
    /// The buffer is a copy of text whose place in the unit is not known: its
    /// positions are not recorded.
    Unknown,
}

/// Make the next parse, which parses a copy of the unit's text starting at
/// unit offset `base` (`None`: an unknown place), record its positions in
/// the unit's offsets. Undo it with [`clear_span_base`] once that parse
/// returns.
// Cost: O(1).
pub(in crate::parser) fn lend_span_base(base: Option<usize>) {
    let lent = match base {
        Some(base) => SpanBase::Copy(base),
        None => SpanBase::Unknown,
    };
    PENDING_SPAN_BASE.with(|p| p.set(Some(lent)));
}

/// Drop a span base no parse adopted.
// Cost: O(1).
pub(in crate::parser) fn clear_span_base() {
    PENDING_SPAN_BASE.with(|p| p.set(None));
}

/// The unit offset that the source offset `offset` stands for, `None` when
/// the source's place in the unit is not known.
// Cost: O(1).
fn unit_position(offset: usize) -> Option<usize> {
    ORIGINAL_SOURCE.with(|s| match s.borrow().span_base {
        SpanBase::Unit => Some(offset),
        SpanBase::Copy(base) => Some(base + offset),
        SpanBase::Unknown => None,
    })
}

/// The source offset of the unit offset `position`, the inverse of
/// [`unit_position`].
// Cost: O(1).
fn source_position(position: usize) -> Option<usize> {
    ORIGINAL_SOURCE.with(|s| match s.borrow().span_base {
        SpanBase::Unit => Some(position),
        SpanBase::Copy(base) => position.checked_sub(base),
        SpanBase::Unknown => None,
    })
}

/// The unit offset of the parser position `input`, when the source being
/// parsed is the unit's text or a copy of it at a known place.
// Cost: O(h), h = leaked heredoc regions.
pub(in crate::parser) fn unit_offset_of(input: &str) -> Option<usize> {
    unit_position(source_offset(input)?)
}

static PRIMARY_MEMO: ParseMemo<Expr> = ParseMemo::new(&PRIMARY_MEMO_TLS, &PRIMARY_MEMO_STATS_TLS);

/// Byte offsets of every line break in a source buffer, ascending
/// ([`crate::str_scan::line_break_offsets`]).
///
/// `current_line_number` is called once per statement *attempt*, backtracking
/// included — hundreds of thousands of times over one module parse — and used
/// to count the newlines in the prefix by rescanning it, which is O(offset) per
/// call and therefore quadratic in the source length. The index turns each
/// lookup into a `partition_point`, so it is built once per parse (the parse
/// already reads every byte) and read in O(log lines) thereafter. Shared as an
/// `Rc` because `snapshot_source_state` clones the origin around every nested
/// sub-parse.
type NewlineIndex = std::rc::Rc<[usize]>;

thread_local! {
    /// The line base the next `set_original_source` adopts; see
    /// [`lend_line_base`].
    static PENDING_LINE_BASE: std::cell::Cell<Option<i64>> = const { std::cell::Cell::new(None) };
}

/// Lend the lines that precede unit offset `offset` to the next parse, which
/// parses a copy of the unit's text starting there, so its `$?LINE` counts
/// from the line the copy came from. Undo with [`clear_line_base`].
pub(in crate::parser) fn lend_line_base(offset: usize) {
    let lines = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        match (&origin.attempts, origin.attempt_base) {
            (Some(attempts), Some(_)) => newlines_before(&attempts.borrow().newlines, offset),
            (_, None) => origin.line_base + newlines_before(origin.newlines(), offset),
            _ => origin.line_base,
        }
    });
    PENDING_LINE_BASE.with(|p| p.set(Some(lines)));
}

/// Drop a line base no parse adopted.
pub(in crate::parser) fn clear_line_base() {
    PENDING_LINE_BASE.with(|p| p.set(None));
}

/// Count the newlines that precede `offset` in a buffer whose newline offsets
/// are `newlines`.
fn newlines_before(newlines: &[usize], offset: usize) -> i64 {
    newlines.partition_point(|&n| n < offset) as i64
}

/// Collect the newline offsets of `source`.
fn newline_index(source: &str) -> NewlineIndex {
    crate::str_scan::line_break_offsets(source).into()
}

/// The source buffer `$?LINE` is computed against: where it lives, how long it
/// is, and where its lines break.
#[derive(Clone)]
struct SourceOrigin {
    ptr: usize,
    len: usize,
    newlines: Option<NewlineIndex>,
    /// The positions at which rakudo's `statement` rule would have been
    /// attempted (see [`record_statement_attempt`]). `None` unless the source
    /// mentions `trace`, the only pragma that makes the numbering observable.
    /// Shared (`Rc`) because [`snapshot_source_state`] clones the origin around
    /// every nested sub-parse, which must keep appending to its own unit's list.
    attempts: Option<std::rc::Rc<RefCell<StatementAttempts>>>,
    /// Set when `attempts` is the *enclosing* unit's list, lent to the parse
    /// of a fragment copied out of it (a regex code block,
    /// [`fragment_attempts`]): the unit offset of the fragment's first byte,
    /// added to every position the fragment records.
    attempt_base: Option<usize>,
    /// The ranges the sink worries name ([`sunk_spans`]). Shared, as
    /// `attempts` is, by the clones made around nested sub-parses.
    sunk_spans: Option<std::rc::Rc<RefCell<sunk_spans::SunkSpans>>>,
    /// What the buffer's offsets are relative to in the unit.
    span_base: SpanBase,
    /// The lines of the enclosing unit that precede this buffer, for a buffer
    /// that is a copy of a fragment of it (a regex code block): `$?LINE` adds
    /// them to the line within the copy.
    line_base: i64,
    /// The buffer's text, for a slang host matching at a place in it
    /// ([`unit_text_at`]).
    text: Option<std::sync::Arc<str>>,
    /// The routine names `text` declares anywhere
    /// ([`unit_declares_routine`]), read on first use.
    routine_names: std::cell::OnceCell<std::rc::Rc<std::collections::HashSet<String>>>,
    /// The unit's key for routine declaration sites ([`routine_site`]): a
    /// stable hash of the unit's text, the enclosing unit's for a copy of a
    /// fragment of it, 0 (no site) for text of an unknown place.
    unit_site: u64,
}

impl SourceOrigin {
    /// No source recorded yet. `const` so the thread-local needs no lazy init.
    // Cost: O(1).
    const fn empty() -> Self {
        Self {
            ptr: 0,
            len: 0,
            newlines: None,
            attempts: None,
            attempt_base: None,
            sunk_spans: None,
            span_base: SpanBase::Unit,
            line_base: 0,
            text: None,
            routine_names: std::cell::OnceCell::new(),
            unit_site: 0,
        }
    }

    fn newlines(&self) -> &[usize] {
        self.newlines.as_deref().unwrap_or(&[])
    }
}

/// A leaked string region from heredoc parsing, with a line-number jump.
#[derive(Clone)]
struct LeakedRegion {
    source: &'static str,
    ptr: usize,
    len: usize,
    /// Byte offset where the line number jumps (after rest_of_line + \n).
    jump_offset: usize,
    /// Line number at the start of the leaked region (before the jump).
    line_before_jump: i64,
    /// Line number after the jump (start of after_terminator content).
    line_after_jump: i64,
    /// Newline offsets within the leaked buffer, for the same reason the
    /// original source carries one.
    newlines: NewlineIndex,
    /// Where the two halves of the leaked buffer were copied from: the text
    /// before the jump and the text after it (see [`source_offset`]).
    before_src: usize,
    after_src: usize,
}

/// Whether the buffer being parsed declares a routine `name`, before or after
/// the place being parsed.
// Cost: O(1); O(n) once per buffer, n = its length.
fn unit_declares_routine(name: &str) -> bool {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        origin.text.as_deref().is_some_and(|text| {
            origin
                .routine_names
                .get_or_init(|| ident::listop_head::declared_routine_names(text).into())
                .contains(name)
        })
    })
}

/// Whether the text of the buffer being parsed contains one of `words`.
// Cost: O(n * w), n = its length, w = `words`.
pub(in crate::parser) fn source_mentions(words: &[&str]) -> bool {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let text = origin.text.as_deref();
        text.is_some_and(|text| words.iter().any(|word| text.contains(word)))
    })
}

/// The text of the buffer being parsed and the character offset of `input`
/// in it, when `input` is the rest of that buffer from some place on (a slang
/// host matches there with the whole buffer as its `.orig`, as rakudo's
/// cursor has, #16888). `None` for a copy of the text (a heredoc's leaked
/// region) or another buffer.
// Cost: O(p), p = the length of the text before `input`.
pub fn unit_text_at(input: &str) -> Option<(std::sync::Arc<str>, usize)> {
    let addr = input.as_ptr() as usize;
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let text = origin.text.clone()?;
        if origin.ptr == 0
            || addr < origin.ptr
            || addr + input.len() != origin.ptr + origin.len
            || text.len() != origin.len
        {
            return None;
        }
        let offset = addr - origin.ptr;
        let before = text.get(..offset)?;
        Some((text.clone(), before.chars().count()))
    })
}

/// The address and length of the buffer being parsed.
// Cost: O(1).
pub fn parsing_buffer() -> (usize, usize) {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        (origin.ptr, origin.len)
    })
}

/// The key of a unit whose text is `source`, for its routine declaration
/// sites: the same in every process, as the compiled-bytecode cache that
/// carries a site from one process into another is keyed by the text too.
// Cost: O(n), n = length of `source`.
fn unit_site_of(source: &str) -> u64 {
    use std::hash::{Hash, Hasher};
    let mut hasher = std::hash::DefaultHasher::new();
    source.hash(&mut hasher);
    hasher.finish()
}

/// The site of a routine declaration whose name was written at `name`
/// (ADR-20879 R1): its unit's text and the name's unit offset, so a
/// declaration parsed again (a parse attempt the parser backs out of, a
/// unit compiled from the bytecode cache) keeps its site. 0 (no site) when
/// either is not known.
// Cost: O(1).
pub(in crate::parser) fn routine_site(name: crate::ast::SrcSpan) -> u64 {
    use std::hash::{Hash, Hasher};
    let unit = ORIGINAL_SOURCE.with(|s| s.borrow().unit_site);
    if unit == 0 || name.from == u32::MAX {
        return 0;
    }
    let mut hasher = std::hash::DefaultHasher::new();
    (unit, name.from).hash(&mut hasher);
    hasher.finish().max(1)
}

/// Set the original source for $?LINE computation.
pub(super) fn set_original_source(source: &str) {
    let newlines = newline_index(source);
    ORIGINAL_SOURCE.with(|s| {
        let span_base = PENDING_SPAN_BASE
            .with(|p| p.take())
            .unwrap_or(SpanBase::Unit);
        let unit_site = match span_base {
            SpanBase::Unit => unit_site_of(source),
            SpanBase::Copy(_) => s.borrow().unit_site,
            SpanBase::Unknown => 0,
        };
        *s.borrow_mut() = SourceOrigin {
            ptr: source.as_ptr() as usize,
            len: source.len(),
            newlines: Some(newlines.clone()),
            attempts: source.contains("trace").then(|| {
                std::rc::Rc::new(RefCell::new(StatementAttempts {
                    newlines: newlines.clone(),
                    ..StatementAttempts::default()
                }))
            }),
            attempt_base: None,
            sunk_spans: Some(Default::default()),
            span_base,
            line_base: PENDING_LINE_BASE.with(|p| p.take()).unwrap_or(0),
            text: Some(std::sync::Arc::from(source)),
            routine_names: std::cell::OnceCell::new(),
            unit_site,
        };
    });
    fragment_attempts::adopt_lent_attempts();
    LEAKED_REGIONS.with(|r| r.borrow_mut().clear());
    source_regions::swap_heredoc_bodies(Vec::new());
    crate::parser::heredoc_readers::clear();
    crate::parser::heredoc_hoist::clear();
    trivia_runs::clear();
}

/// The positions at which rakudo's `statement` rule is attempted in the unit
/// being parsed, which is what its `$*STATEMENT_ID` counts for `use trace`.
///
/// mutsu cannot keep a counter: its parser backtracks, and a statement can be
/// parsed several times -- and, through a speculative pass, *before* the
/// statement that encloses it has been seen. Each attempt is instead recorded
/// by source position, once, and a statement's number is the rank of its
/// position among all of them once the unit is fully parsed
/// ([`take_statement_numbering`]).
#[derive(Default)]
pub(in crate::parser) struct StatementAttempts {
    /// Sorted source offsets of the attempts.
    positions: Vec<usize>,
    /// Whether any `use trace` hook was made, i.e. whether the numbering will
    /// be read at all.
    hooked: bool,
    /// The newline offsets of the unit's own text: a fragment parsed on the
    /// lent list reports its lines relative to its copy, and adds the lines of
    /// the unit that precede the copy (see [`current_line_number`]).
    newlines: NewlineIndex,
}

/// Record that rakudo's `statement` rule is attempted at `input`, returning the
/// position's source offset, and whether this call is what recorded it (which a
/// caller that may have to take the attempt back needs to know, see
/// [`forget_statement_attempt`]).
///
/// `None` when the unit never mentions `trace` (nothing can observe the
/// numbering, so nothing is recorded) or `input` is not in the source buffer.
// Cost: O(log a) to locate the position plus O(a) to insert it out of order, a = attempts recorded; an in-order parse appends.
pub(in crate::parser) fn record_statement_attempt(input: &str) -> Option<(usize, bool)> {
    let (attempts, offset) = attempt_offset(input)?;
    let mut attempts = attempts.borrow_mut();
    let fresh = match attempts.positions.binary_search(&offset) {
        Ok(_) => false,
        Err(index) => {
            attempts.positions.insert(index, offset);
            true
        }
    };
    Some((offset, fresh))
}

/// Take back an attempt [`record_statement_attempt`] reported as new: the
/// speculative parse that made it failed, so rakudo never made it either.
// Cost: O(log a) to locate the position plus O(a) to remove it.
pub(in crate::parser) fn forget_statement_attempt(input: &str) {
    let Some((attempts, offset)) = attempt_offset(input) else {
        return;
    };
    let mut attempts = attempts.borrow_mut();
    if let Ok(index) = attempts.positions.binary_search(&offset) {
        attempts.positions.remove(index);
    }
}

/// The attempt list of the unit being parsed and the unit offset of `input`
/// in it -- shifted by the fragment's base when the list is lent
/// ([`fragment_attempts`]).
fn attempt_offset(input: &str) -> Option<(std::rc::Rc<RefCell<StatementAttempts>>, usize)> {
    let (attempts, base) = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        (origin.attempts.clone(), origin.attempt_base)
    });
    Some((attempts?, source_offset(input)? + base.unwrap_or(0)))
}

/// Whether the unit being parsed records statement attempts at all, i.e.
/// mentions `trace`. A cheap guard for callers that would do work to find
/// the position of an attempt.
pub(in crate::parser) fn records_statement_attempts() -> bool {
    ORIGINAL_SOURCE.with(|s| s.borrow().attempts.is_some())
}

/// Note that a `use trace` hook refers to the numbering, so the finished unit
/// has to have it applied.
pub(in crate::parser) fn note_statement_hook() {
    if let Some(attempts) = ORIGINAL_SOURCE.with(|s| s.borrow().attempts.clone()) {
        attempts.borrow_mut().hooked = true;
    }
}

/// The sorted attempt positions of the unit just parsed, if a `use trace` hook
/// needs them: the statement with the hook at offset `p` is number
/// `positions.partition_point(|&q| q < p) + 1`.
pub(in crate::parser) fn take_statement_numbering() -> Option<Vec<usize>> {
    // A fragment parsed on a lent list is numbered with its enclosing unit,
    // which is not finished yet.
    let attempts = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        origin
            .attempt_base
            .is_none()
            .then(|| origin.attempts.clone())
    })??;
    let mut attempts = attempts.borrow_mut();
    attempts
        .hooked
        .then(|| std::mem::take(&mut attempts.positions))
}

/// The sorted attempt positions of the unit so far, if a `use trace` hook
/// needs them: what [`take_statement_numbering`] will return for the
/// statements already parsed, since every later attempt lies after them. For a
/// `BEGIN` that runs before the unit is finished (ADR-17558 slice 5).
// Cost: O(1) plus `f`.
pub(in crate::parser) fn with_statement_numbering<R>(f: impl FnOnce(&[usize]) -> R) -> Option<R> {
    let attempts = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        origin
            .attempt_base
            .is_none()
            .then(|| origin.attempts.clone())
    })??;
    let attempts = attempts.borrow();
    attempts.hooked.then(|| f(&attempts.positions))
}

/// Opaque snapshot of the parser's source-location state (the `$?LINE` origin
/// pointer plus any registered heredoc leaked regions). Used to save/restore
/// around nested sub-parses (`parse_program_partial`) so a best-effort module
/// or `EVAL` parse does not leave `ORIGINAL_SOURCE` dangling at a dropped buffer
/// — which would collapse the enclosing parse's line numbers to 1.
pub(in crate::parser) struct SourceState {
    original: SourceOrigin,
    leaked: Vec<LeakedRegion>,
    heredoc_bodies: Vec<std::rc::Rc<str>>,
    trivia: trivia_runs::TriviaRuns,
}

/// Snapshot the current source-location state.
pub(in crate::parser) fn snapshot_source_state() -> SourceState {
    let original = ORIGINAL_SOURCE.with(|s| s.borrow().clone());
    let leaked = LEAKED_REGIONS.with(|r| r.borrow().clone());
    SourceState {
        original,
        leaked,
        heredoc_bodies: source_regions::heredoc_bodies(),
        trivia: trivia_runs::snapshot(),
    }
}

/// Restore a previously-snapshotted source-location state.
pub(in crate::parser) fn restore_source_state(state: SourceState) {
    ORIGINAL_SOURCE.with(|s| *s.borrow_mut() = state.original);
    LEAKED_REGIONS.with(|r| *r.borrow_mut() = state.leaked);
    source_regions::swap_heredoc_bodies(state.heredoc_bodies);
    trivia_runs::restore(state.trivia);
}

/// Whether the empty-or-not position `input` is the end of the whole source
/// being parsed, rather than the end of a fragment sliced out of it (an
/// interpolation block's body). A position outside every known buffer counts
/// as the end.
// Cost: O(h), h = leaked heredoc regions, as `source_offset`.
pub(in crate::parser) fn is_source_end(input: &str) -> bool {
    if !input.is_empty() {
        return false;
    }
    let len = ORIGINAL_SOURCE.with(|s| s.borrow().len);
    source_offset(input).is_none_or(|offset| offset >= len)
}

/// Whether nothing but blanks stands before `input` on its line of the
/// original source; `None` where that is unknown.
// Cost: O(h + b), h = leaked heredoc regions, b = the blanks.
pub(in crate::parser) fn opens_line(input: &str) -> Option<bool> {
    let at = source_offset(input)?;
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let line = origin.text.as_deref()?.get(..at)?;
        let line = line.trim_end_matches([' ', '\t']);
        Some(line.is_empty() || line.ends_with(['\n', '\u{feff}']))
    })
}

/// The byte offset in the original source that the parser position `input`
/// was copied from, following heredoc leaked buffers back to the text they
/// copy; `None` for a buffer the source never contained. Positions compare in
/// source order through this, whichever buffer they were parsed from.
// Cost: O(h), h = leaked heredoc regions registered by this parse.
pub(in crate::parser) fn source_offset(input: &str) -> Option<usize> {
    let mut addr = input.as_ptr() as usize;
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 {
            return None;
        }
        LEAKED_REGIONS.with(|r| {
            let regions = r.borrow();
            // Each step moves into the buffer a region was copied from, which
            // was registered earlier, so the walk ends within `regions.len()`.
            for _ in 0..=regions.len() {
                if addr >= origin.ptr && addr <= origin.ptr + origin.len {
                    return Some(addr - origin.ptr);
                }
                let region = regions
                    .iter()
                    .find(|region| addr >= region.ptr && addr <= region.ptr + region.len)?;
                let offset = addr - region.ptr;
                addr = if offset < region.jump_offset {
                    region.before_src + offset.min(region.jump_offset.saturating_sub(1))
                } else {
                    region.after_src + (offset - region.jump_offset)
                };
            }
            None
        })
    })
}

/// The byte length of source a parse starting at `text` consumed, when it
/// stopped at `rest`. A parse that read a heredoc continues in a leaked copy
/// of the text with the heredoc's body cut out, so `rest` need not lie in
/// `text`'s buffer: then both positions are mapped back to the source
/// ([`source_offset`]) and the length is the distance between them there.
// Cost: O(1) when `rest` lies in `text`; O(h) otherwise, h = leaked heredoc
// regions, as `source_offset`.
pub fn consumed_len(text: &str, rest: &str) -> usize {
    let (start, end) = (text.as_ptr() as usize, text.as_ptr() as usize + text.len());
    let at = rest.as_ptr() as usize;
    if at >= start && at + rest.len() <= end {
        return at - start;
    }
    match (source_offset(text), source_offset(rest)) {
        (Some(from), Some(to)) if to >= from && to - from <= text.len() => to - from,
        _ => text.len().saturating_sub(rest.len()),
    }
}

pub use container::{
    angle_word_is_numeric_literal, angle_word_literal, angle_words_expr, context_statements,
    context_statements_expr,
};
pub use string::{QuoteWordsPart, normalized_quote, quotewords_spelled_parts, word_quote_items};

/// Whether only whitespace separates `input` from a line break before it.
// Cost: O(h + w), h = leaked heredoc regions, w = whitespace stepped back over.
pub(in crate::parser) fn line_break_before(input: &str) -> bool {
    source_offset(input).is_some_and(|at| {
        ORIGINAL_SOURCE.with(|s| {
            let origin = s.borrow();
            let before = origin.text.as_deref().and_then(|text| text.get(..at));
            before.is_some_and(|b| b[b.trim_end().len()..].contains(['\n', '\r']))
        })
    })
}

/// What `read` makes of the text before `input`, without the white space and
/// the comments that end it. `None` where the text is not known.
// Cost: O(h + g + l), h = leaked heredoc regions, g = the text left out,
// l = the last line of the text.
pub(in crate::parser) fn with_text_before<T>(input: &str, read: impl Fn(&str) -> T) -> Option<T> {
    let at = source_offset(input)?;
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let text = origin.text.as_deref()?;
        text.get(..at)?;
        let end = crate::parser::second_term::end_of_text_before(text, at);
        text.get(..end).map(read)
    })
}

/// The length of the white space and the comments in front of `input`.
// Cost: as `with_text_before`.
pub(in crate::parser) fn gap_before(input: &str) -> usize {
    let end = with_text_before(input, str::len);
    let at = source_offset(input);
    at.zip(end).map_or(0, |(at, end)| at.saturating_sub(end))
}

/// The source being parsed, as a number of its own.
// Cost: O(1).
pub(in crate::parser) fn source_unit() -> usize {
    ORIGINAL_SOURCE.with(|s| s.borrow().ptr)
}

/// The opening bracket just before `input` in the unit's source, with only
/// whitespace between.
// Cost: O(h + w), h = leaked heredoc regions, w = whitespace stepped back over.
pub(in crate::parser) fn bracket_before(input: &str) -> Option<crate::parser::unclosed::Opener> {
    let from = source_offset(input)?;
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let before = origin.text.as_deref()?.get(..from)?.trim_end();
        let bracket = before.chars().next_back()?;
        let at = before.len() - bracket.len_utf8();
        let opens = matches!(bracket, '(' | '[' | '{' | '<' | '«' | '\'');
        opens.then(|| crate::parser::unclosed::Opener {
            unit: origin.ptr,
            bracket,
            at,
            line: origin.line_base + newlines_before(origin.newlines(), at) + 1,
        })
    })
}

/// Compute the 1-based line number of `input` within the original source.
/// The text of the unit being parsed (`$?SOURCE`); `None` in a copy of a part
/// of it, which does not know the rest.
// Cost: O(n), n = length of the text.
pub(in crate::parser) fn unit_text() -> Option<String> {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        match (origin.span_base, &origin.text) {
            (SpanBase::Unit, Some(text)) => Some(text.to_string()),
            _ => None,
        }
    })
}

pub(in crate::parser) fn current_line_number(input: &str) -> i64 {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 {
            return 1;
        }
        let input_ptr = input.as_ptr() as usize;
        if input_ptr >= origin.ptr && input_ptr <= origin.ptr + origin.len {
            let offset = input_ptr - origin.ptr;
            // A fragment copied out of the enclosing unit starts on the line
            // its copy came from.
            let unit_lines = origin.line_base;
            return unit_lines + newlines_before(origin.newlines(), offset) + 1;
        }
        // Check leaked regions (from heredoc parsing)
        LEAKED_REGIONS.with(|r| {
            for region in r.borrow().iter() {
                if input_ptr >= region.ptr && input_ptr <= region.ptr + region.len {
                    let offset = input_ptr - region.ptr;
                    if offset < region.jump_offset {
                        return region.line_before_jump + newlines_before(&region.newlines, offset);
                    } else {
                        // Newlines in `[jump_offset, offset)`: the ones before
                        // the offset, minus the ones before the jump.
                        return region.line_after_jump
                            + (newlines_before(&region.newlines, offset)
                                - newlines_before(&region.newlines, region.jump_offset));
                    }
                }
            }
            1
        })
    })
}

/// The span a statement parsed from `start` up to `end` occupies in the original
/// source (ADR-10723 §4): from its first character to its last, the
/// terminating `;` and the whitespace around it left out, as Rakudo's
/// `RakuAST::Origin` ranges are, and so are the comments `ws` consumed after
/// the last token ([`trivia_runs`]). `SrcSpan::NONE` when either position is
/// outside the source (text only a leaked buffer holds).
// Cost: O(h + w), h = leaked heredoc regions, w = trailing whitespace, `;` and comments.
pub(in crate::parser) fn statement_span(start: &str, end: &str) -> crate::ast::SrcSpan {
    trimmed_span(start, end, true)
}

/// The span a term parsed from `start` up to `end` occupies: as
/// [`statement_span`], but a trailing `;` is the term's own (`q;a;`).
// Cost: O(h + w), h = leaked heredoc regions, w = trailing whitespace and comments.
pub(in crate::parser) fn term_span(start: &str, end: &str) -> crate::ast::SrcSpan {
    trimmed_span(start, end, false)
}

/// `start..end` in the original source without the whitespace (and, with
/// `semicolons`, the `;`) and the recorded comment runs at its end.
// Cost: O(h + w), h = leaked heredoc regions, w = text trimmed.
fn trimmed_span(start: &str, end: &str, semicolons: bool) -> crate::ast::SrcSpan {
    use crate::ast::SrcSpan;
    let end = source_regions::end_on_marker_line(start, end).unwrap_or(end);
    let (Some(from), Some(to)) = (source_offset(start), source_offset(end)) else {
        return SrcSpan::NONE;
    };
    if to < from {
        return SrcSpan::NONE;
    }
    let text = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        // SAFETY: (ptr, len) was recorded from a live `&str` by
        // `set_original_source`, and `from <= to <= len` was checked by
        // `source_offset` (both positions lie in the source buffer).
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(
                origin.ptr as *const u8,
                origin.len,
            ))
        };
        let text = full.get(from..to)?;
        // Step back over whitespace, `;` (when asked) and the comment runs `ws` recorded.
        let mut len = text.len();
        loop {
            if let Some(start) = trivia_runs::start_of_run_ending_at(origin.ptr + from + len)
                && start >= origin.ptr + from
            {
                len = start - origin.ptr - from;
                continue;
            }
            let trimmed = text[..len]
                .trim_end_matches(|c: char| c.is_whitespace() || (semicolons && c == ';'));
            if trimmed.len() == len {
                break;
            }
            len = trimmed.len();
        }
        Some(len)
    });
    match (text, unit_position(from)) {
        (Some(len), Some(from)) => SrcSpan::new(from, from + len),
        _ => SrcSpan::NONE,
    }
}

/// The empty span at the end of the text before `end`, with the whitespace
/// just before `end` stepped back over: where the statement a modifier
/// follows ends. A comment there is part of the statement, as in Rakudo
/// (`say 1 #c` NL `if $x` has the call at `0..8`).
// Cost: O(h + w), h = leaked heredoc regions, w = whitespace stepped back over.
pub(in crate::parser) fn trimmed_end(end: &str) -> crate::ast::SrcSpan {
    use crate::ast::SrcSpan;
    let Some(to) = source_offset(end) else {
        return SrcSpan::NONE;
    };
    let at = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        // SAFETY: (ptr, len) was recorded from a live `&str` by
        // `set_original_source`, and `to <= len` was checked by
        // `source_offset` (the position lies in the source buffer).
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(
                origin.ptr as *const u8,
                origin.len,
            ))
        };
        Some(full.get(..to)?.trim_end().len())
    });
    match at.and_then(unit_position) {
        Some(at) => SrcSpan::new(at, at),
        None => SrcSpan::NONE,
    }
}

/// The byte range from `start` to `end` in the unit's source, as consumed:
/// nothing is trimmed. `SrcSpan::NONE` when either position is outside the
/// source.
// Cost: O(h), h = leaked heredoc regions.
pub(in crate::parser) fn source_span(start: &str, end: &str) -> crate::ast::SrcSpan {
    match (source_offset(start), source_offset(end)) {
        (Some(from), Some(to)) if from <= to => match (unit_position(from), unit_position(to)) {
            (Some(from), Some(to)) => crate::ast::SrcSpan::new(from, to),
            _ => crate::ast::SrcSpan::NONE,
        },
        _ => crate::ast::SrcSpan::NONE,
    }
}

/// The range of a block's statements, as a RakuAST `StatementList`'s: from
/// `first` (where its first statement starts) to the end of its last
/// statement (`last`) and the `;` terminators after it, the whitespace and
/// comments before each `;` included. `inside` is the text between the
/// braces; when anything but whitespace and comments surrounds the
/// statements in it (Pod, a declarator comment, text the statements do not
/// account for), the range is `SrcSpan::NONE`.
// Cost: O(n), n = length of the text around the statements.
pub(in crate::parser) fn statement_list_range(
    first: usize,
    last: usize,
    inside: crate::ast::SrcSpan,
) -> crate::ast::SrcSpan {
    let range = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 {
            return None;
        }
        // SAFETY: (ptr, len) was recorded from a live `&str` by
        // `set_original_source`; the slice is only read within `len`.
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(
                origin.ptr as *const u8,
                origin.len,
            ))
        };
        // `first`, `last` and `inside` are unit offsets; the text is read
        // from the buffer, whose offsets may be a copy's.
        let base = inside.from as usize;
        let text = full.get(source_position(base)?..source_position(inside.to as usize)?)?;
        let end = crate::source_comments::statement_list_end(
            text,
            first.checked_sub(base)?,
            last.checked_sub(base)?,
        )?;
        Some(base + end)
    });
    match range {
        Some(to) => crate::ast::SrcSpan::new(first, to),
        None => crate::ast::SrcSpan::NONE,
    }
}

/// Reconstruct the `pre`/`post` source spans around an eject point, for the
/// `pre`/`post` attributes of compile-time errors such as `X::Syntax::Confused`.
/// `eject` must be a sub-slice of the original source positioned at the point
/// the parser gave up. Returns the current line's text before the eject (`pre`)
/// and from the eject onward (`post`), or `None` if the eject is outside the
/// original source buffer (e.g. a leaked heredoc region).
pub(in crate::parser) fn source_span_at(eject: &str) -> Option<(String, String)> {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let (src_ptr, src_len) = (origin.ptr, origin.len);
        if src_ptr == 0 {
            return None;
        }
        let eject_ptr = eject.as_ptr() as usize;
        if eject_ptr < src_ptr || eject_ptr > src_ptr + src_len {
            return None;
        }
        let offset = eject_ptr - src_ptr;
        // SAFETY: (src_ptr, src_len) was recorded from a live `&str` and `offset`
        // is within `[0, src_len]`, so this reconstructs the original source slice.
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(src_ptr as *const u8, src_len))
        };
        let pre_full = &full[..offset];
        let post_full = &full[offset..];
        // Limit to the current line (rakudo truncates the eject context per line).
        let pre = pre_full.rsplit('\n').next().unwrap_or(pre_full).to_string();
        let post = post_full
            .split('\n')
            .next()
            .unwrap_or(post_full)
            .to_string();
        Some((pre, post))
    })
}

/// Whether nothing but whitespace, comments and Pod precedes the parser
/// position `at` in the unit's source: `at` starts the unit's first
/// statement. `true` when `at` is outside the recorded source (a buffer the
/// parse made for itself), which nothing can be said about.
// Cost: O(p), p = the length of the source before `at`.
pub(in crate::parser) fn is_first_in_source(at: &str) -> bool {
    let Some(offset) = source_offset(at) else {
        return true;
    };
    let prefix = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 || offset > origin.len {
            return None;
        }
        // SAFETY: as in `source_span_at`: (ptr, len) was recorded from a live
        // `&str` and `offset` is within `[0, len]`.
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(
                origin.ptr as *const u8,
                origin.len,
            ))
        };
        full.get(..offset).map(str::to_string)
    });
    let Some(prefix) = prefix else {
        return true;
    };
    // A UTF-8 byte-order mark opening the file is no statement (#18872's
    // check rejected `\u{FEFF}use v6;`, HTTP::Core and Math::Constants).
    let prefix = prefix.strip_prefix('\u{FEFF}').unwrap_or(&prefix);
    matches!(super::helpers::ws_bol(prefix), Ok((rest, ())) if rest.is_empty())
}

/// The (at most) `n` characters of the original source right before `at`, or
/// an empty string when `at` is outside the recorded source buffer. A loop
/// `Label` quotes this much context in its `.gist`.
// Cost: O(n) plus the char-boundary walk back from `at`.
pub(in crate::parser) fn source_chars_before(at: &str, n: usize) -> String {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let (src_ptr, src_len) = (origin.ptr, origin.len);
        let at_ptr = at.as_ptr() as usize;
        if src_ptr == 0 || at_ptr < src_ptr || at_ptr > src_ptr + src_len {
            return String::new();
        }
        let offset = at_ptr - src_ptr;
        // SAFETY: as in `source_span_at`: (src_ptr, src_len) was recorded from
        // a live `&str` and `offset` is within `[0, src_len]`.
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(src_ptr as *const u8, src_len))
        };
        let prefix = &full[..offset];
        let start = prefix
            .char_indices()
            .rev()
            .nth(n.saturating_sub(1))
            .map_or(0, |(i, _)| i);
        if n == 0 {
            String::new()
        } else {
            prefix[start..].to_string()
        }
    })
}

/// The 1-based line of the last non-whitespace source character before `at`
/// (a block body's `{`, whose following whitespace the caller already
/// skipped), or `at`'s own line when `at` is outside the recorded source.
// Cost: O(w + log n), w = whitespace skipped back, n = newlines of the source.
pub(in crate::parser) fn line_before_whitespace(at: &str) -> i64 {
    let before = ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        let (src_ptr, src_len) = (origin.ptr, origin.len);
        let at_ptr = at.as_ptr() as usize;
        if src_ptr == 0 || at_ptr < src_ptr || at_ptr > src_ptr + src_len {
            return None;
        }
        // SAFETY: as in `source_span_at`: (src_ptr, src_len) was recorded from
        // a live `&str` and `at_ptr - src_ptr` is within `[0, src_len]`.
        let full = unsafe {
            std::str::from_utf8_unchecked(std::slice::from_raw_parts(src_ptr as *const u8, src_len))
        };
        // Just past the last non-whitespace character: still on its line,
        // since only the newlines before an offset count. A slice of the
        // recorded buffer, so the line lookup below takes the same path as
        // for any parser input.
        let end = full[..at_ptr - src_ptr].trim_end().len();
        Some(&full[end..])
    });
    current_line_number(before.unwrap_or(at))
}

/// The 1-based line of the original source that `eject` points at, or `None`
/// when it is outside the recorded source buffer. For diagnostics that have to
/// name a line in their own message text rather than in error metadata (rakudo
/// writes "(`{{` was at line 1)" for an unterminated embedded comment).
pub(in crate::parser) fn source_line_at(eject: &str) -> Option<usize> {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 {
            return None;
        }
        let eject_ptr = eject.as_ptr() as usize;
        if eject_ptr < origin.ptr || eject_ptr > origin.ptr + origin.len {
            return None;
        }
        let offset = eject_ptr - origin.ptr;
        Some(newlines_before(origin.newlines(), offset) as usize + 1)
    })
}

/// Check if the given parser input pointer is within the original source buffer
/// or a registered leaked region.
pub(in crate::parser) fn is_within_original_source(input: &str) -> bool {
    ORIGINAL_SOURCE.with(|s| {
        let origin = s.borrow();
        if origin.ptr == 0 {
            return false;
        }
        let input_ptr = input.as_ptr() as usize;
        if input_ptr >= origin.ptr && input_ptr <= origin.ptr + origin.len {
            return true;
        }
        // Also check leaked regions
        LEAKED_REGIONS.with(|r| {
            r.borrow()
                .iter()
                .any(|region| input_ptr >= region.ptr && input_ptr <= region.ptr + region.len)
        })
    })
}

/// Whether `rest` is the end of the source being parsed, not of a part of it
/// that is parsed on its own (the code in a string).
// Cost: O(1).
pub(in crate::parser) fn at_end_of_source(rest: &str) -> bool {
    rest.is_empty()
        && ORIGINAL_SOURCE.with(|s| {
            let origin = s.borrow();
            origin.ptr != 0 && rest.as_ptr() as usize == origin.ptr + origin.len
        })
}

/// Whether `rest` lies entirely within a registered heredoc leaked region — a
/// buffer `Box::leak`ed once by `parse_to_heredoc_with_flags` and never
/// freed, so every byte in it stays valid for the rest of the process.
///
/// A heredoc whose marker line carries trailing code (`is Q:to[END], 'x';`)
/// splices that code onto the text after the terminator and returns the
/// splice as its remainder, which is not a subslice of the input it was
/// parsed from. `ParseMemo::store` uses this to admit such a remainder
/// anyway instead of refusing to cache the entry — the refusal is what made
/// every backtracking attempt re-parse (and re-leak) the same heredoc from
/// scratch, multiplying cost at every level of block nesting (#9674).
pub(in crate::parser) fn is_within_leaked_region(rest: &str) -> bool {
    let start = rest.as_ptr() as usize;
    let end = start.saturating_add(rest.len());
    LEAKED_REGIONS.with(|r| {
        r.borrow()
            .iter()
            .any(|region| start >= region.ptr && end <= region.ptr.saturating_add(region.len))
    })
}

pub(super) fn reset_primary_memo() {
    PRIMARY_MEMO.reset();
}

pub(super) fn primary_memo_stats() -> (usize, usize, usize) {
    PRIMARY_MEMO.stats()
}

// Re-exports used by other modules
pub(in crate::parser) use misc::arrow_lambda as arrow_lambda_pub;
pub(in crate::parser) use misc::{
    colonpair_expr, parse_block_body, refuse_you_are_here, wrap_colonpair_sink_source,
};
pub(in crate::parser) use number::wrap_divergent_literal;
pub(in crate::parser) use regex::{
    paren_call_args, parse_bounded_call_arg_list, parse_call_arg_list, parse_capture_arg_list,
};

/// Note where `expr`, parsed from `input` up to `rest`, was written, for a
/// parse that keeps origins for the RakuAST conversion (ADR-10723 Stage 2,
/// `parser::term_origins`).
// Cost: O(1) when the parse keeps no origins, O(n) otherwise, n = size of
// `expr`.
pub(in crate::parser) fn note_origin(input: &str, rest: &str, expr: &Expr) {
    if crate::parser::term_origins::noting()
        && crate::parser::term_origins::is_new(input, rest, expr)
    {
        // An object hash (`:{ 1 => 2 }`, `:{}.elems`) starts at its `{` in
        // Rakudo: the `:` is not part of the term's range.
        let start = match input.strip_prefix(':') {
            Some(brace) if brace.starts_with('{') => brace,
            _ => input,
        };
        crate::parser::term_origins::note(expr, term_span(start, rest));
    }
}

pub(super) fn primary(input: &str) -> PResult<'_, Expr> {
    let mut fresh = true;
    let (rest, expr) = primary_term(input, &mut fresh)?;
    // A remembered term was noted when it was first read.
    if fresh {
        note_origin(input, rest, &expr);
    }
    Ok((rest, expr))
}

fn primary_term<'a>(input: &'a str, fresh: &mut bool) -> PResult<'a, Expr> {
    // A thread that may grow continues on a fresh stack segment (ADR-17392).
    crate::grow_and_reenter!(primary_term(input, fresh));
    let _nesting = crate::parser::NestingGuard::enter(input)?;
    // A plain number is read again as fast as it is remembered.
    if input.as_bytes().first().is_some_and(u8::is_ascii_digit)
        && !crate::parser::term_origins::noting()
        && !crate::parser::stmt::simple::slang_reads_terms()
        && let Some((rest, expr)) = plain_number::plain_literal(input)
    {
        number::refuse_glued_word(&input[..input.len() - rest.len()], rest)?;
        return Ok((rest, expr));
    }
    if let Some(cached) = PRIMARY_MEMO.get(input) {
        *fresh = false;
        return cached;
    }
    let result = (|| {
        let input_len = input.len();
        let mut best_error = BestError::default();
        // A term can never begin with `=>` (the fat-comma infix) — no
        // alternative below could ever consume it. Seed the best-error
        // candidate with rakudo's `X::Syntax::InfixInTermPosition` up front so
        // it wins (over the generic "expected primary expression" fallback)
        // once every alternative below has failed too. Stays SOFT (not an
        // early `return Err`): `primary()` is itself called from speculative
        // hypotheses elsewhere (e.g. `keyword_literal`'s `END`/`BEGIN`/…
        // phaser-prefix reading tries `=> expr` as the phaser's operand before
        // falling back to reading `END` as a plain bareword), and those must
        // still be free to abandon this hypothesis and try the next one.
        // `==>` (the feed operator) is a 3-character prefix and does not
        // match this 2-character check.
        // See `news/2026-08/infix-in-term-position-diagnosis.md`.
        // `,` is the same story: no term begins with the comma infix, so an
        // empty slot in a list or an argument list (`(1, , 3)`, `f(1, , 3)`,
        // `my @a = 1, , 2`) is rakudo's `X::Syntax::InfixInTermPosition` too,
        // not a generic "Confused". Nor does one begin with an `=`, so the
        // longest infix spelled there is the one to name.
        let operator = input
            .after_fat_arrow()
            .and_then(|after| input.strip_suffix(after))
            .or_else(|| ident::infix_after_listop::infix_only(input))
            .or_else(|| input.starts_with(',').then_some(","));
        if let Some(op) = operator {
            let after = &input[op.len()..];
            best_error.offer(PError::infix_in_term_position(op, after), input_len);
        }
        // A slang's own `term` / `value` / `number` productions compete ahead of
        // the built-in ones (ADR-15762 §2.1).
        if let Some(hooked) = crate::parser::stmt::simple::term_hook(input) {
            return hooked;
        }
        // A slang's `numish` override runs where the literal is read, with the
        // text it was written as.
        fn numish_slang<'a>(input: &'a str, parsed: PResult<'a, Expr>) -> PResult<'a, Expr> {
            let (rest, expr) = parsed?;
            let source = &input[..input.len() - rest.len()];
            number::refuse_glued_word(source, rest)?;
            crate::parser::stmt::simple::numish_hook(expr, source).map(|expr| (rest, expr))
        }
        // The numish forms that are not numbers to the Rust parser's number rules
        // but are `numish` to the grammar: `NaN`, `Inf`, `∞`, `<1/2>`, `<1+2i>`.
        fn numish_slang_literal<'a>(
            input: &'a str,
            parsed: PResult<'a, Expr>,
        ) -> PResult<'a, Expr> {
            let (rest, expr) = parsed?;
            let source = &input[..input.len() - rest.len()];
            if !is_special_numish_literal(source) {
                return Ok((rest, expr));
            }
            crate::parser::stmt::simple::numish_hook(expr, source).map(|expr| (rest, expr))
        }
        macro_rules! try_primary {
            ($expr:expr) => {
                match $expr {
                    Ok(r) => return Ok(r),
                    Err(err) => {
                        if err.is_fatal() {
                            return Err(err);
                        }
                        best_error.offer(err, input_len);
                    }
                }
            };
        }

        // `$x`, `@x`, `%x`: of the alternatives below only a declared term or
        // circumfix is tried before the variable and can start with a sigil. A
        // variable that does not parse goes through the whole table.
        if let [
            sigil @ (b'$' | b'@' | b'%'),
            b'a'..=b'z' | b'A'..=b'Z' | b'_',
            ..,
        ] = input.as_bytes()
        {
            try_primary!(ident::declared_term_symbol(input));
            try_primary!(ident::declared_circumfix_op(input));
            try_primary!(match sigil {
                b'$' => var::scalar_var(input),
                b'@' => var::array_var(input),
                _ => var::hash_var(input),
            });
        }
        if let Some(plain) = plain_number::plain_literal(input) {
            return numish_slang(input, Ok(plain));
        }
        try_primary!(numish_slang(input, number::dot_decimal(input)));
        try_primary!(hexfloat::hex_float(input));
        try_primary!(numish_slang(input, number::decimal(input)));
        try_primary!(numish_slang(input, number::integer(input)));
        try_primary!(numish_slang(input, number::generic_radix(input)));
        try_primary!(numish_slang(input, number::unicode_numeric_literal(input)));
        // A declarator registered through a `use`d module's EXPORTHOW::DECLARE
        // block, as a term: `(model Foo { })`, `given model C is table<c> { } { }`.
        try_primary!(declare_keyword_term(input));
        // User-declared term symbols must be checked before keyword literals so
        // that e.g. `\term:<e²ˣ>` shadows the built-in constant `e`.
        try_primary!(ident::declared_term_symbol(input));
        // Declaration syntax precedes imported values, but explicit terms win.
        try_primary!(misc::anon_role_expr(input));
        try_primary!(misc::anon_class_expr(input));
        try_primary!(misc::anon_grammar_expr(input));
        try_primary!(misc::package_term(input));
        try_primary!(ident::imported_value_term(input));
        try_primary!(string::single_quoted_string(input));
        try_primary!(string::smart_single_quoted_string(input));
        try_primary!(string::double_quoted_string(input));
        try_primary!(string::smart_double_quoted_string(input));
        try_primary!(string::big_q_string(input));
        try_primary!(string::qx_string(input));
        try_primary!(string::q_string(input));
        try_primary!(string::corner_bracket_string(input));
        try_primary!(regex::regex_lit(input));
        try_primary!(regex::version_lit(input));
        try_primary!(numish_slang_literal(input, ident::keyword_literal(input)));
        try_primary!(regex::topic_method_call(input));
        try_primary!(container::stacked_contextualizer(input));
        try_primary!(container::itemized_paren_expr(input));
        try_primary!(container::itemized_bracket_expr(input));
        try_primary!(container::itemized_brace_expr(input));
        // User-declared circumfix operators must be checked before variable parsers
        // so that e.g. circumfix:<@ @> is recognized before `@` is parsed as an array sigil.
        try_primary!(ident::declared_circumfix_op(input));
        try_primary!(var::scalar_var(input));
        try_primary!(container::list_context_paren_expr(input));
        try_primary!(var::array_var(input));
        try_primary!(container::percent_hash_literal(input));
        try_primary!(container::hash_context_paren_expr(input));
        try_primary!(var::hash_var(input));
        try_primary!(var::code_var(input));
        try_primary!(container::paren_expr(input));
        try_primary!(misc::reduction_op(input));
        try_primary!(container::array_literal(input));
        try_primary!(container::double_angle_term(input));
        try_primary!(numish_slang_literal(input, container::angle_term(input)));
        try_primary!(container::french_quote_term(input));
        try_primary!(ident::whatever(input));
        try_primary!(misc::capture_literal(input));
        try_primary!(misc::arrow_lambda(input));
        try_primary!(misc::block_or_hash_expr(input));
        // ::Foo class literal (type object reference)
        try_primary!(ident::class_literal(input));
        try_primary!(misc::colonpair_expr(input));

        // Indirect object notation (`new Foo:`): tried after every other
        // primary form so it can never shadow labels/adverbs/method calls.
        try_primary!(misc::indirect_method_call(input));

        match ident::identifier_or_call(input) {
            Ok((rest, _)) if let Some(error) = super::nqp_ops::refuse(input, rest) => Err(error),
            Ok(r) => Ok(r),
            Err(err) => {
                if err.is_fatal() {
                    return Err(err);
                }
                best_error.offer(err, input_len);
                Err(best_error
                    .into_error()
                    .unwrap_or_else(|| PError::expected_at("primary expression", input)))
            }
        }
    })();
    let mut result = result;
    if let Ok((rest, expr)) = &mut result {
        super::decl_doc::attach_anon(input, rest, expr);
    }
    PRIMARY_MEMO.store(input, &result);
    result
}

/// [`crate::parser::stmt::class::declare_decl`] in expression position: the
/// declaration is a statement evaluated for its type object, as for
/// `(class Foo { })`.
fn declare_keyword_term(input: &str) -> PResult<'_, Expr> {
    if crate::parser::stmt::simple::declare_keyword_names().is_empty() {
        return Err(PError::expected("declarator term"));
    }
    let (rest, stmt) = crate::parser::stmt::class::declare_term_decl(input)?;
    Ok((rest, Expr::DoStmt(Box::new(stmt))))
}

/// Whether `source` is a numeric literal the grammar's `numish` covers without
/// being an integer, decimal or radix number: `NaN`, `Inf`, `∞`, a rational
/// `<1/2>` or a complex `<1+2i>`.
// Cost: O(n), n = length of the literal.
fn is_special_numish_literal(source: &str) -> bool {
    if matches!(source, "NaN" | "Inf" | "∞") {
        return true;
    }
    let Some(inner) = source.strip_prefix('<').and_then(|s| s.strip_suffix('>')) else {
        return false;
    };
    let number = |s: &str| {
        let s = s.strip_prefix(['+', '-']).unwrap_or(s);
        !s.is_empty()
            && s.chars()
                .all(|c| c.is_ascii_digit() || c == '.' || c == '_')
    };
    if let Some((num, den)) = inner.split_once('/') {
        return number(num) && number(den);
    }
    inner.strip_suffix('i').is_some_and(|body| {
        body.rfind(['+', '-'])
            .filter(|at| *at > 0)
            .is_some_and(|at| number(&body[..at]) && number(&body[at + 1..]))
    })
}

/// This module's per-unit thread-locals, for [`crate::parser::unit_state::suspend`].
// Cost: O(1).
pub(in crate::parser) fn suspend_unit_state(unit: &mut crate::parser::unit_state::SuspendedUnit) {
    unit.take(&PRIMARY_MEMO_TLS, HashMap::default());
    unit.take(&ORIGINAL_SOURCE, SourceOrigin::empty());
    unit.take(&LEAKED_REGIONS, Vec::new());
    source_regions::suspend_unit_state(unit);
    crate::parser::heredoc_readers::suspend_unit_state(unit);
    crate::parser::heredoc_hoist::suspend_unit_state(unit);
    unit.take_cell(&PENDING_SPAN_BASE, None);
    unit.take_cell(&PENDING_LINE_BASE, None);
    trivia_runs::suspend_unit_state(unit);
    fragment_attempts::suspend_unit_state(unit);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Stmt;

    #[test]
    fn parse_integer() {
        let (rest, expr) = primary("42").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(42)))
        );
    }

    #[test]
    fn parse_hex() {
        let (rest, expr) = primary("0xFF").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(255)))
        );
    }

    #[test]
    fn parse_no_rat_literal() {
        // Raku no longer has numerator/denominator Rat literals in expression context.
        // `1/4` is parsed as Int(1) followed by `/4`, not as Rat(1,4).
        let (rest, expr) = primary("1/4").unwrap();
        assert_eq!(rest, "/4");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(1)))
        );
    }

    #[test]
    fn parse_scalar() {
        let (rest, expr) = primary("$x").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::Var(ref n) if n.as_str() == "x"));
    }

    #[test]
    fn parse_twigil_var() {
        let (rest, expr) = primary("$*OUT").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::Var(ref n) if n.as_str() == "*OUT"));
    }

    #[test]
    fn parse_code_var_operator_with_double_angle_delimiter() {
        let (rest, expr) = primary("&infix:<<(==)>>").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::CodeVar(ref n) if n.as_str() == "infix:<(==)>"));
    }

    #[test]
    fn parse_angle_single() {
        let (rest, expr) = primary("<hello>").unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello"))
        );
    }

    #[test]
    fn parse_angle_list() {
        let (rest, expr) = primary("<a b c>").unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::ArrayLiteral(ref items) if items.len() == 3));
    }

    #[test]
    fn parse_percent_hash_literal_colonpair() {
        let (rest, expr) = primary("%(:a)").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Hash(pairs, _) => {
                assert_eq!(pairs.len(), 1);
                assert_eq!(pairs[0].0, "a");
                // A bare colonpair keeps no value (it is `ColonPair::True`).
                assert!(pairs[0].1.is_none());
            }
            _ => panic!("expected hash literal"),
        }
    }

    #[test]
    fn parse_brace_hash_literal_mixed_pair_and_positional_items() {
        // `{ a => 1, "b", 2 }`: after the pair, the elements stay where they
        // were written; the composer pairs them in order, as in Rakudo.
        let (rest, expr) = primary("{ a => 1, \"b\", 2 }").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::HashComposer,
                inner,
            } => {
                let Expr::ArrayLiteral(items) = *inner else {
                    panic!("expected the composer's elements");
                };
                assert_eq!(items.len(), 3);
                assert!(matches!(&items[0], Expr::Binary { .. }));
                assert!(
                    matches!(&items[2], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(2)))
                );
            }
            _ => panic!("expected hash composer"),
        }
    }

    #[test]
    fn parse_brace_hash_literal_pair_with_expression_value() {
        let (rest, expr) = primary("{ status => * != 0 }").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Hash(pairs, _) => {
                assert_eq!(pairs.len(), 1);
                assert_eq!(pairs[0].0, "status");
                assert!(pairs[0].1.is_some());
            }
            _ => panic!("expected hash literal"),
        }
    }

    #[test]
    fn parse_typed_hash_literal_with_non_string_keys() {
        // Object hash `:{ ... }` parses as an object-hash node (the runtime
        // builds a Mu-keyed, `.WHICH`-keyed hash) with expression-typed keys
        // (e.g., regex keys) preserved as entries.
        let (rest, expr) = primary(":{ :42foo, (True) => False, 42e0 => 1 }").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Ast(node) => match *node {
                crate::ast::parsed::ParsedExpr::ObjectHash(entries) => {
                    assert_eq!(entries.len(), 3)
                }
                other => panic!("expected an object hash, got {:?}", other),
            },
            _ => panic!("expected an object hash node, got {:?}", expr),
        }
    }

    #[test]
    fn parse_brace_hash_literal_with_hash_spread() {
        let (rest, expr) = primary("{year => 1984, %args}").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Contextualizer {
                kind: crate::ast::ContextKind::HashComposer,
                inner,
            } => {
                let Expr::ArrayLiteral(items) = *inner else {
                    panic!("expected the composer's element list");
                };
                assert_eq!(items.len(), 2);
                assert!(matches!(
                    &items[0],
                    Expr::Binary {
                        op: crate::token_kind::TokenKind::FatArrow,
                        ..
                    }
                ));
                assert!(matches!(&items[1], Expr::HashVar(n) if n.as_str() == "args"));
            }
            _ => panic!("expected a HashComposer contextualizer"),
        }
    }

    #[test]
    fn parse_itemized_paren_expr() {
        let (rest, expr) = primary("$(1,2)").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Contextualizer { kind, .. } => {
                assert_eq!(kind, crate::ast::ContextKind::Item);
            }
            _ => panic!("expected Contextualizer(Item)"),
        }
    }

    #[test]
    fn parse_empty_call_args_with_internal_whitespace() {
        let (rest, expr) = primary("foo(   )").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Call { name, args, .. } => {
                assert_eq!(name, crate::sym!("foo"));
                assert_eq!(args.len(), 1);
            }
            _ => panic!("expected call expression"),
        }
    }

    #[test]
    fn parse_empty_capture_literal_with_internal_whitespace() {
        let (rest, expr) = primary("\\(   )").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::CaptureLiteral(items, true) => assert!(items.is_empty()),
            _ => panic!("expected capture literal"),
        }
    }

    #[test]
    fn parse_topic_angle_lookup() {
        let (rest, expr) = primary(".<path>").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Index { target, index, .. } => {
                assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "_"));
                assert!(
                    matches!(&*index, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "path"))
                );
            }
            _ => panic!("expected topical angle lookup"),
        }
    }

    #[test]
    fn parse_topic_brace_lookup() {
        let (rest, expr) = primary(".{'path'}").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Index { target, index, .. } => {
                assert!(matches!(*target, Expr::Var(ref n) if n.as_str() == "_"));
                assert!(
                    matches!(&*index, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "path"))
                );
            }
            _ => panic!("expected topical brace lookup"),
        }
    }

    #[test]
    fn parse_itemized_bracket_expr() {
        let (rest, expr) = primary("$[1,2]").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::MethodCall {
                target, name, args, ..
            } => {
                assert_eq!(name, crate::sym!("item"));
                assert!(args.is_empty());
                assert!(matches!(*target, Expr::BracketArray(ref elems, _) if elems.len() == 2));
            }
            _ => panic!("expected itemized bracket method call"),
        }
    }

    #[test]
    fn parse_dq_interpolation() {
        let (rest, expr) = primary("\"hello $x world\"").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::StringInterpolation(_)));
    }

    #[test]
    fn parse_sq_with_escaped_qq_interpolation() {
        let (rest, expr) = primary("'a\\qq[$x]b'").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::StringInterpolation(_)));
    }

    #[test]
    fn parse_q_c_literal() {
        let (rest, expr) = primary("q:c/%08b/").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "%08b"))
        );
    }

    #[test]
    fn parse_q_c_closure_interpolation() {
        let (rest, expr) = primary("q:c/%0{$bits}b/").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::StringInterpolation(ref parts) if parts.len() == 3));
    }

    #[test]
    fn parse_pointy_slurpy_param_method_call() {
        let (rest, expr) = primary("(-> *@a { }).count").unwrap();
        assert_eq!(rest, ".count");
        assert!(matches!(
            expr.peel_parens(),
            Expr::AnonSubParams { param_defs, .. }
                if param_defs.len() == 1
                    && param_defs[0].slurpy
                    && param_defs[0].name == "@a"
        ));
    }

    #[test]
    fn parse_pointy_capture_param_method_call() {
        let (rest, expr) = primary("(-> |c { }).count").unwrap();
        assert_eq!(rest, ".count");
        assert!(matches!(
            expr.peel_parens(),
            Expr::AnonSubParams { param_defs, .. }
                if param_defs.len() == 1
                    && param_defs[0].slurpy
                    && param_defs[0].sigilless
                    && param_defs[0].name == "c"
        ));
    }

    #[test]
    fn parse_big_q_to_heredoc() {
        let src = "Q:to/END/\nhello\nEND\n";
        let (rest, expr) = primary(src).unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello\n"))
        );
    }

    #[test]
    fn parse_big_q_to_angle_heredoc() {
        let src = "Q:to<--END-->;\nhello\n--END--\n";
        let (rest, expr) = primary(src).unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, ";\n");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello\n"))
        );
    }

    #[test]
    fn parse_big_q_to_heredoc_with_indented_terminator() {
        let src = "Q:to/END/\nhello\n    END\n";
        let (rest, expr) = primary(src).unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello\n"))
        );
    }

    #[test]
    fn parse_q_to_heredoc_with_space_before_delimiter() {
        let src = "q:to /END/;\nhello\nEND\n";
        let (rest, expr) = primary(src).unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, ";\n");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello\n"))
        );
    }

    #[test]
    fn parse_match_regex_with_repetition_modifiers() {
        // `:x` is an expression evaluated where the match runs (#18833), so
        // it rides beside the value, not on it.
        for src in ["m:2x/ab/", "m:x(2)/ab/"] {
            let (rest, expr) = primary(src).unwrap();
            assert_eq!(rest, "");
            assert!(
                matches!(
                    &expr,
                    Expr::MatchRegexDynamicAdverbs { value: v, x_expr: Some(x), nth_expr: None, .. }
                        if matches!(x.as_ref(), Expr::Literal(n) if n.as_int() == Some(2))
                            && v.pattern() == "ab" && v.adverbs().is_some_and(|a| !a.exhaustive)
                ),
                "{src}: {expr:?}"
            );
        }
    }

    #[test]
    fn parse_q_o_format_quote() {
        // The adverb came with 6.e.
        let saved = crate::parser::current_language_version();
        crate::parser::set_current_language_version("6.e.PREVIEW");
        let parsed = primary("q:o/%5s/");
        crate::parser::set_current_language_version(&saved);
        let (rest, expr) = parsed.unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Call { ref name, ref args, .. }
                if *name == crate::sym!("__mutsu_make_format")
                    && args.len() == 1
                    && matches!(&args[0], Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "%5s"))
        ));
    }

    #[test]
    fn parse_qq_format_quote_with_interpolation() {
        // The adverb came with 6.e.
        let saved = crate::parser::current_language_version();
        crate::parser::set_current_language_version("6.e.PREVIEW");
        let parsed = primary("qq:format/%$s5/");
        crate::parser::set_current_language_version(&saved);
        let (rest, expr) = parsed.unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Call { ref name, ref args, .. }
                if *name == crate::sym!("__mutsu_make_format")
                    && args.len() == 1
                    && matches!(args[0], Expr::StringInterpolation(_))
        ));
    }

    #[test]
    fn perl5_regex_adverb_is_not_allowed() {
        // Rakudo and roast dropped Perl 5 regexes (ADR-0138): `:P5`/`:Perl5`
        // is an adverb no quoting construct takes.
        for src in ["m:P5/a/", "rx:Perl5/a/", "s:P5/a/b/", "S:Perl5/a/b/"] {
            assert!(primary(src).is_err(), "{src} must not parse");
        }
    }

    #[test]
    fn parse_match_regex_with_compact_adverbs() {
        // `:s` is a modifier the source tree keeps as a QuotedRegex adverb.
        let (rest, expr) = primary("ms/ab cd/").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            &expr,
            Expr::MatchRegexTree { value: v, tree }
                if tree.adverbs.len() == 1 && v.pattern() == ":s ab cd" && v.adverbs().is_some_and(|a| a.sigspace)
        ));
    }

    #[test]
    fn parse_match_regex_with_adverb_and_ws_before_braced_delim() {
        let (rest, expr) = primary("m:exhaustive { s o+ }").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            &expr,
            Expr::MatchRegexTree { value: v, .. }
                if v.pattern() == " s o+ " && v.adverbs().is_some_and(|a| a.exhaustive)
        ));
    }

    #[test]
    fn parse_hash_literal_with_semicolon_separator() {
        let (rest, expr) = primary("{ out => \"x\"; }").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::Hash(ref pairs, _) if pairs.len() == 1));
    }

    #[test]
    fn parse_token_term_literal() {
        // An anonymous `token` ratchets, exactly like a named one.
        let (rest, expr) = primary("token { <foo> }").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if lit.as_regex().is_some_and(|r| r.pattern().trim_end() == ":ratchet <foo>"))
        );
    }

    #[test]
    fn parse_regex_term_literal_does_not_ratchet() {
        let (rest, expr) = primary("regex { <foo> }").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if lit.as_regex().is_some_and(|r| r.pattern().trim_end() == "<foo>"))
        );
    }

    #[test]
    fn parse_token_term_with_signature() {
        // `<deflongname>? <signature>? '{' <p6regex> '}'` — the name and the
        // signature are independently optional (#8293).
        let (rest, expr) = primary("token ($x) { $x \\d+ }").unwrap();
        assert_eq!(rest, "");
        let Expr::Literal(lit) = &expr else {
            panic!("expected a literal, got {expr:?}");
        };
        let regex = lit.as_regex().expect("a regex literal");
        let crate::ast::regex_lit::RegexLitKind::Code {
            signature: Some(sig),
        } = regex.kind()
        else {
            panic!("signature is carried");
        };
        assert_eq!(sig.len(), 1);
        assert_eq!(sig[0].name, "x");
    }

    #[test]
    fn parse_package_stash_lookup_term() {
        let (rest, expr) = primary("A::").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::PseudoStash(ref s) if s.as_str() == "A::"));
    }

    #[test]
    fn parse_root_stash_symbol_lookup_term() {
        let (rest, expr) = primary("::<$x>").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Index { target, index, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(s) if s.as_str() == "::")
                && matches!(index.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "$x"))
        ));
    }

    #[test]
    fn parse_root_stash_brace_lookup_term() {
        let (rest, expr) = crate::parser::expr::expression("::{'$x'}").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Index { target, index, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(s) if s.as_str() == "::")
                && matches!(index.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "$x"))
        ));
    }

    #[test]
    fn parse_root_stash_term() {
        let (rest, expr) = primary("::").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::PseudoStash(ref s) if s.as_str() == "::"));
    }

    #[test]
    fn parse_pseudo_package_bare_symbol_lookup_term() {
        let (rest, expr) = primary("MY::<Foo>").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Index { target, index, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(s) if s.as_str() == "MY::")
                    && matches!(index.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "Foo"))
        ));
    }

    #[test]
    fn parse_scalar_var_root_stash_symbol_lookup() {
        let (rest, expr) = primary("$::<bear>").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Index { target, index, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(s) if s.as_str() == "::")
                && matches!(index.as_ref(), Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "bear"))
        ));
    }

    #[test]
    fn parse_scalar_var_with_dynamic_package_segment() {
        let (rest, expr) = primary("$Terrain::($mountain)::mountain").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::SymbolicDeref { sigil, .. } if sigil == "$"
        ));
    }

    #[test]
    fn parse_anonymous_role_expr() {
        let (rest, expr) = primary("role { method foo { 1 } }").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::DoStmt(_)));
    }

    #[test]
    fn primary_memo_reuses_result() {
        reset_primary_memo();
        let (rest, expr) = primary("42").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(42)))
        );
        let (rest2, expr2) = primary("42").unwrap();
        assert_eq!(rest2, "");
        assert!(
            matches!(&expr2, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Int(42)))
        );
    }

    #[test]
    fn primary_bare_at_sigil_parses_as_anon_array() {
        let (rest, expr) = primary("@").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::ArrayVar(ref n) if n.starts_with("__ANON_ARRAY_")));
    }

    #[test]
    fn primary_parses_array_match_var() {
        let (rest, expr) = primary("@$/").unwrap();
        assert_eq!(rest, "");
        // `@$/` is a positional deref of the SCALAR `$/` — a `.list` method call
        // on it, the same node `@($/)` builds — not the array variable `@/`.
        // (The `%$/` counterpart below has always been a `.hash` call.)
        assert!(matches!(
            expr,
            Expr::MethodCall {
                ref target,
                ref name,
                ..
            } if matches!(target.as_ref(), Expr::Grouped(inner) if matches!(inner.as_ref(), Expr::Var(n) if n.as_str() == "/"))
                && name.resolve() == "list"
        ));
    }

    #[test]
    fn primary_parses_hash_match_var() {
        let (rest, expr) = primary("%$/").unwrap();
        assert_eq!(rest, "");
        // %$/ is now parsed as a .hash method call on $/ (hash coercion)
        assert!(matches!(
            expr,
            Expr::MethodCall {
                ref target,
                ref name,
                ..
            } if matches!(target.as_ref(), Expr::Var(n) if n.as_str() == "/")
                && name.resolve() == "hash"
        ));
    }

    #[test]
    fn primary_reports_invalid_qualified_identifier_tail() {
        let (rest, expr) = primary("Foo::").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::PseudoStash(ref s) if s.as_str() == "Foo::"));
    }

    #[test]
    fn primary_reports_missing_listop_argument() {
        let err = primary("shift :").unwrap_err();
        assert!(err.message().contains("listop argument expression"));
    }

    #[test]
    fn primary_parses_produce_as_expr_listop() {
        let (rest, expr) = primary("produce *+*, 1..10").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Call { name, args, .. } => {
                assert_eq!(name, crate::sym!("produce"));
                assert_eq!(args.len(), 2);
            }
            _ => panic!("expected produce call expression"),
        }
    }

    #[test]
    fn primary_reports_invalid_reduction_list_item() {
        let err = primary("[+] 1, :").unwrap_err();
        assert!(err.message().contains("reduction list"));
    }

    #[test]
    fn primary_reduction_call_style_with_parenthesized_argument() {
        let (rest, expr) = primary("is([+](^20 .grep: *.is-prime), 77)").unwrap();
        let expr = crate::parser::test_lower::expr(expr);
        assert_eq!(rest, "");
        match expr {
            Expr::Call { name, args, .. } => {
                assert_eq!(name, crate::sym!("is"));
                match &args[0] {
                    Expr::Reduction { expr, .. } => {
                        assert!(matches!(&**expr, Expr::MethodCall { .. }));
                    }
                    _ => panic!("expected reduction expression as first argument"),
                }
            }
            _ => panic!("expected call expression"),
        }
    }

    #[test]
    fn primary_reduction_call_style_with_parenthesized_list_argument() {
        let (rest, expr) = primary("is([===]($foo, $_foo2, $_foo1), 77)").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Call { name, args, .. } => {
                assert_eq!(name, crate::sym!("is"));
                match &args[0] {
                    Expr::Reduction { expr, .. } => {
                        assert!(matches!(&**expr, Expr::ArrayLiteral(_)));
                    }
                    _ => panic!("expected reduction expression as first argument"),
                }
            }
            _ => panic!("expected call expression"),
        }
    }

    #[test]
    fn primary_accepts_cross_reduction_operator() {
        let (rest, expr) = primary("[X] Mu.new X Mu xx 2").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(expr, Expr::Reduction { ref op, .. } if op.as_str() == "X"));
    }

    #[test]
    fn primary_reports_invalid_anon_sub_params() {
        let err = primary("sub ($x,)").unwrap_err();
        assert!(err.message().contains("Missing block"));
    }

    #[test]
    fn primary_parses_keyword_named_sub_calls() {
        let (rest, sub_expr) = primary("sub('foobar')").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(sub_expr, Expr::Call { ref name, .. } if *name == crate::sym!("sub")));

        let (rest, my_expr) = primary("my($x)").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(my_expr, Expr::Call { ref name, .. } if *name == crate::sym!("my")));

        let (rest, loop_expr) = primary("loop(5)").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(loop_expr, Expr::Call { ref name, .. } if *name == crate::sym!("loop")));
    }

    #[test]
    fn primary_parses_named_sub_literal_in_expression_context() {
        let (rest, expr) = primary("sub f { 42 }").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::DoStmt(ref stmt) if matches!(**stmt, Stmt::SubDecl { ref name, .. } if *name == crate::sym!("f"))
        ));
    }

    #[test]
    fn primary_big_q_bang_delimiter() {
        reset_primary_memo();
        let (rest, expr) = primary("Q!hello!").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello"))
        );
    }

    #[test]
    fn primary_big_q_bracket_delimiter() {
        reset_primary_memo();
        let (rest, expr) = primary("Q{hello world}").unwrap();
        assert_eq!(rest, "");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello world"))
        );
    }

    #[test]
    fn primary_big_q_bang_with_newline() {
        reset_primary_memo();
        let (rest, expr) = primary("Q!hello!\n").unwrap();
        assert_eq!(rest, "\n");
        assert!(
            matches!(&expr, Expr::Literal(lit) if matches!(lit.view(), crate::ast::LitView::Str(s) if s == "hello"))
        );
    }

    #[test]
    fn primary_qx_backtick_form() {
        reset_primary_memo();
        let (rest, expr) = primary("qx`pwd`").unwrap();
        assert_eq!(rest, "");
        assert!(matches!(
            expr,
            Expr::Call { ref name, ref args, .. } if name.as_str() == crate::ast::quote_processing::EXEC && args.len() == 1
        ));
    }

    #[test]
    fn primary_qx_interpolates_command() {
        // qx does NOT interpolate $x — only qqx does.
        // qx uses q-style backslash processing (\\ → \).
        reset_primary_memo();
        let (rest, expr) = primary("qx{echo $x}").unwrap();
        assert_eq!(rest, "");
        match expr {
            Expr::Call { name, args, .. } => {
                assert_eq!(name.as_str(), crate::ast::quote_processing::EXEC);
                assert_eq!(args.len(), 1);
                assert!(matches!(args[0], Expr::Literal(_)));
            }
            _ => panic!("expected qx call expression"),
        }
    }
}
