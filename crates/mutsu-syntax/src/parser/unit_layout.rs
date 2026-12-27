//! Where the Pod blocks of a unit are and where its `=finish` line ends its
//! code: the lines after that are the unit's `$=finish` data.
//!
//! Only the parser can tell those lines from the same text inside a string, a
//! regex or a comment, so they are noted where it skips blanks at the start of
//! a line. What reads the source of a unit afterwards asks [`split`] and
//! [`known`].

use std::cell::{Cell, RefCell};
use std::collections::VecDeque;
use std::hash::{Hash, Hasher};

/// How many units with a line that opens with `=` are remembered.
const REMEMBERED: usize = 64;

/// The Pod of one unit, by byte offsets into its source.
#[derive(Clone, Debug, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct Layout {
    /// Where the line of each top-level Pod directive starts, in order.
    pods: Vec<usize>,
    /// Where the `=finish` line starts.
    finish: Option<usize>,
}

impl Layout {
    /// Whether a Pod directive of the unit is on the line that starts at `at`.
    // Cost: O(log p), p = the unit's directives.
    pub fn has_pod_at(&self, at: usize) -> bool {
        self.pods.binary_search(&at).is_ok()
    }

    /// Whether the unit's directives are on the lines that start at `starts`.
    // Cost: O(p), p = the unit's directives.
    pub fn has_pods(&self, starts: &[usize]) -> bool {
        self.pods == starts
    }
}

/// What the parse of a unit found, as the lengths of the source from each
/// line on: a parser sees the rest of the source, not its offset.
#[derive(Default)]
struct Found {
    pods: Vec<usize>,
    finish: Option<usize>,
}

/// The hash and the length of a source, and its layout.
type Known = ((u64, usize), Layout);

thread_local! {
    static FOUND: RefCell<Found> = RefCell::new(Found::default());
    /// Whether [`FOUND`] holds anything.
    static ANY: Cell<bool> = const { Cell::new(false) };
    static UNITS: RefCell<VecDeque<Known>> = const { RefCell::new(VecDeque::new()) };
}

/// The data after the `=finish` line that opens `text`, if one does: nothing
/// but blanks follows the directive.
// Cost: O(l), l = length of the line.
fn data(text: &str) -> Option<&str> {
    let after = text.strip_prefix("=finish")?;
    let (line, data) = after.split_once('\n').unwrap_or((after, ""));
    line.trim_matches([' ', '\t', '\r'])
        .is_empty()
        .then_some(data)
}

/// The end of the unit, when `text`, at the start of a line of its code behind
/// `margin`, is its `=finish` line. A piece of code with an end of its own has
/// none.
// Cost: O(l), l = length of the line.
pub(super) fn skip_finish<'a>(margin: &str, text: &'a str) -> Option<&'a str> {
    if super::in_fragment_parse() {
        return None;
    }
    data(text)?;
    ANY.set(true);
    FOUND.with_borrow_mut(|found| found.finish = Some(margin.len() + text.len()));
    Some(&text[text.len()..])
}

/// `text` opens a Pod block, behind `margin` on its line.
// Cost: O(1) amortized.
pub(super) fn note_pod(margin: &str, text: &str) {
    if super::in_fragment_parse() {
        return;
    }
    ANY.set(true);
    FOUND.with_borrow_mut(|found| found.pods.push(margin.len() + text.len()));
}

/// The parse of one unit; the enclosing unit's goes on when it is dropped.
pub(super) struct Unit {
    outer: Option<Found>,
}

impl Unit {
    // Cost: O(1).
    pub(super) fn begin() -> Self {
        Unit {
            outer: ANY.replace(false).then(|| FOUND.take()),
        }
    }

    /// Remember the layout of `source`, which this unit's parse read, and
    /// answer its `$=finish` data.
    // Cost: O(n + p log p), n = length of `source`, p = its Pod directives.
    pub(super) fn finish(&self, source: &str) -> Option<String> {
        if !ANY.get() && !may_hold_pod(source) {
            return None;
        }
        let found = FOUND.take();
        ANY.set(false);
        // A line met twice by two attempts at one statement is noted twice.
        let offset = |length: usize| source.len().checked_sub(length);
        let mut pods: Vec<usize> = found.pods.into_iter().filter_map(offset).collect();
        pods.sort_unstable();
        pods.dedup();
        let finish = found.finish.and_then(offset);
        remember(source, Layout { pods, finish });
        split(source).1.map(str::to_string)
    }
}

impl Drop for Unit {
    fn drop(&mut self) {
        let outer = self.outer.take();
        ANY.set(outer.is_some());
        FOUND.set(outer.unwrap_or_default());
    }
}

/// Whether a line of `source` opens with `=`.
// Cost: O(n), n = length of `source`.
fn may_hold_pod(source: &str) -> bool {
    source
        .match_indices('=')
        .any(|(at, _)| line_start(source, at).is_some())
}

/// The start of the line of `source` on which only blanks stand before `at`.
// Cost: O(b), b = those blanks.
fn line_start(source: &str, at: usize) -> Option<usize> {
    let start = source[..at].trim_end_matches([' ', '\t']).len();
    (start == 0 || source[..start].ends_with('\n')).then_some(start)
}

/// Let [`split`] and [`known`] answer for `source`, a unit that was parsed
/// here or in the run that cached it.
// Cost: O(n), n = length of `source`.
pub fn remember(source: &str, layout: Layout) {
    let key = key(source);
    UNITS.with_borrow_mut(|units| {
        units.retain(|unit| unit.0 != key);
        if units.len() == REMEMBERED {
            units.pop_front();
        }
        units.push_back((key, layout));
    });
}

/// The layout of `source`, if it is a unit that was parsed and that has a line
/// that opens with `=`.
// Cost: O(n), n = length of `source`.
pub fn known(source: &str) -> Option<Layout> {
    let key = key(source);
    UNITS.with_borrow(|units| {
        let unit = units.iter().find(|unit| unit.0 == key);
        unit.map(|unit| unit.1.clone())
    })
}

// Cost: O(n), n = length of `source`.
fn key(source: &str) -> (u64, usize) {
    let mut hasher = std::hash::DefaultHasher::new();
    source.hash(&mut hasher);
    (hasher.finish(), source.len())
}

/// The code of the unit `source` and the `$=finish` data after its `=finish`
/// line, if it has one. For a source no parse has read yet it is the first
/// line that reads as one.
// Cost: O(n), n = length of `source`.
pub fn split(source: &str) -> (&str, Option<&str>) {
    if !source.contains("=finish") {
        return (source, None);
    }
    let start = match known(source) {
        Some(layout) => layout.finish,
        None => source.match_indices("=finish").find_map(|(at, _)| {
            data(&source[at..])?;
            line_start(source, at)
        }),
    };
    let Some((code, line)) = start.and_then(|start| source.split_at_checked(start)) else {
        return (source, None);
    };
    (
        code.strip_suffix('\n').unwrap_or(code),
        data(line.trim_start_matches([' ', '\t'])),
    )
}
