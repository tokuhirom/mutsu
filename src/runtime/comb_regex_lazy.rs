//! A lazy `Str.comb(Regex)` (#9929, ADR-0119 §3): the Seq finds its matches
//! as it is pulled, so `("a" x 2_000_000).comb(/a/).head(2)` scans two
//! matches' worth of the subject, not all of it.
//!
//! The Seq's source is a [`SeqSource::Iterator`](crate::value::SeqSource)
//! over a built-in `RegexCombIterator` instance, driven natively the way
//! `Seq.from-loop`'s `FromLoopIterator` is: a pull resumes the regex scan
//! where the previous scan stopped (`Interpreter::regex_find_all_from`). A
//! full read (`.elems`, `.join`) is one scan of everything, as the eager
//! comb was.
//!
//! One scan step re-decodes the subject's chars, so a run of one-element
//! pulls (`for`, `.map`, `pull-one`) must not scan once per element: the
//! first scan finds a small batch, the second finds every match left, and
//! pulls are served from the buffered matches. A whole run of pulls costs at
//! most two scans, O(n + m), n = chars, m = matches.

use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, StrBody, Value, ValueView};
use std::sync::Arc;

/// The class name of the iterator behind a lazy `comb(Regex)` Seq.
pub(crate) const REGEX_COMB_ITERATOR: &str = "RegexCombIterator";

/// Subjects at least this many bytes long comb lazily. A shorter one is
/// combed at once, which costs less than building the iterator; the result
/// is the same, because only a regex that runs no code and sets no capture
/// marker takes this path.
pub(crate) const LAZY_COMB_MIN_BYTES: usize = 4096;

/// The batch the first short pull scans for.
const FIRST_BATCH: usize = 64;

const ATTR_TEXT: &str = "rc_text";
const ATTR_PATTERN: &str = "rc_pattern";
/// Char index the next scan starts at; `-1` once the subject ran out.
const ATTR_POS: &str = "rc_pos";
/// Matches the `$limit` still allows the scans to find.
const ATTR_LEFT: &str = "rc_left";
/// The matches the last scan found, how many of them pulls have taken, and
/// the size of the last batch.
const ATTR_BUF: &str = "rc_buf";
const ATTR_BUF_TAKEN: &str = "rc_buf_taken";
const ATTR_BATCH: &str = "rc_batch";

/// A Seq over the matches of `pattern` in `text`, at most `limit` of them,
/// found as the Seq is pulled.
// Cost: O(1); nothing is matched until the Seq is pulled.
pub(crate) fn lazy_comb_regex_seq(text: Arc<StrBody>, pattern: String, limit: usize) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(ATTR_TEXT.to_string(), Value::str_shared(text));
    attrs.insert(ATTR_PATTERN.to_string(), Value::str(pattern));
    attrs.insert(ATTR_POS.to_string(), Value::int(0));
    attrs.insert(ATTR_LEFT.to_string(), Value::int(to_i64(limit)));
    attrs.insert(ATTR_BUF.to_string(), Value::array(Vec::new()));
    attrs.insert(ATTR_BUF_TAKEN.to_string(), Value::int(0));
    attrs.insert(ATTR_BATCH.to_string(), Value::int(0));
    let iterator = Value::make_instance(Symbol::intern(REGEX_COMB_ITERATOR), attrs);
    Value::seq_deferred_bare_values(crate::value::SeqSource::Iterator(iterator))
}

pub(crate) use crate::value::is_regex_comb_iterator;

fn to_i64(n: usize) -> i64 {
    i64::try_from(n).unwrap_or(i64::MAX)
}

impl Interpreter {

    /// A lazy `comb(Regex)` Seq that `.map` / `.grep` is about to walk is
    /// read in one scan first: its matches have no side effects to pace, and
    /// the eager callback loop is cheaper than a lazy stage pulling one
    /// element at a time. Every other value passes through.
    // Cost: O(1), or one scan of the subject for a lazy comb.
    pub(crate) fn settle_regex_comb_seq(
        &mut self,
        target: Value,
    ) -> Result<Value, RuntimeError> {
        if let ValueView::Seq(body) = target.view()
            && body
                .unpulled_iterator()
                .is_some_and(|it| is_regex_comb_iterator(&it))
        {
            // Pulled to the end, the body is an ordinary reified Seq, which
            // `method` then consumes as it would any other.
            body.extend_from_iterator(usize::MAX, |iterator, count, out| {
                self.pull_iterator_prefix_into(iterator, count, out)
            })?;
        }
        Ok(target)
    }

    /// Pull up to `limit` more matches from a `RegexCombIterator`: from the
    /// matches an earlier scan buffered, then from a new scan resuming where
    /// the last one stopped. An ended iterator yields nothing.
    // Cost: O(k) for k matches served from the buffer; a scan costs O(n) to
    // decode the subject's chars (n = its length) plus the engine's walk up
    // to its batch's last match, and O(p) more to slice a non-ASCII subject
    // (p = chars up to that match). A run of pulls scans at most twice.
    pub(crate) fn pull_regex_comb(
        &mut self,
        iterator: &Value,
        limit: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let ValueView::Instance { attributes, .. } = iterator.view() else {
            return Ok(Vec::new());
        };
        let (text, pattern, buf, taken, pos, left, batch) = {
            let attrs = attributes.as_map();
            let text = match attrs.get(ATTR_TEXT).map(Value::view) {
                Some(ValueView::Str(s)) => Arc::clone(&s),
                _ => return Ok(Vec::new()),
            };
            let pattern = attrs
                .get(ATTR_PATTERN)
                .map(Value::to_string_value)
                .unwrap_or_default();
            let int_of = |key: &str| match attrs.get(key).map(Value::view) {
                Some(ValueView::Int(n)) => n,
                _ => 0,
            };
            let buf = attrs
                .get(ATTR_BUF)
                .cloned()
                .unwrap_or_else(|| Value::array(Vec::new()));
            (
                text,
                pattern,
                buf,
                usize::try_from(int_of(ATTR_BUF_TAKEN)).unwrap_or(0),
                usize::try_from(int_of(ATTR_POS)).ok(),
                usize::try_from(int_of(ATTR_LEFT)).unwrap_or(0),
                usize::try_from(int_of(ATTR_BATCH)).unwrap_or(0),
            )
        };
        // Serve what the last scan buffered first (only the taken elements
        // are copied, so a run of one-element pulls stays linear).
        let mut out: Vec<Value> = {
            let items = buf.as_list_items().unwrap_or(&[]);
            let start = taken.min(items.len());
            let end = start.saturating_add(limit).min(items.len());
            items[start..end].to_vec()
        };
        let mut taken = taken + out.len();
        let mut buf = buf;
        let (mut pos, mut left, mut batch) = (pos, left, batch);
        let mut scanned = false;
        if out.len() < limit
            && let Some(from) = pos
            && left > 0
        {
            let need = limit - out.len();
            // A full read scans everything at once. A short pull scans a
            // first batch; a pull past it means the consumer walks the
            // matches (`for`, `.map`), so the second scan takes the rest.
            let want = if batch == 0 {
                need.max(FIRST_BATCH)
            } else {
                usize::MAX
            }
            .min(left);
            let spans = self.regex_find_all_from(&pattern, text.as_str(), from, want);
            // Resume after the last match, one char further after an empty
            // one, as the eager scan does. A short scan means the subject ran
            // out.
            pos = match spans.last() {
                Some(&(start, end)) if spans.len() == want => {
                    Some(if end > start { end } else { start + 1 })
                }
                _ => None,
            };
            left = if pos.is_some() { left - spans.len() } else { 0 };
            batch = want;
            let mut found = crate::runtime::methods_dispatch_match::char_span_strs(&text, &spans);
            let rest = found.split_off(need.min(found.len()));
            out.extend(found);
            buf = Value::array(rest);
            taken = 0;
            scanned = true;
        }
        attributes.insert(ATTR_BUF_TAKEN, Value::int(to_i64(taken)));
        if scanned {
            attributes.insert(ATTR_BUF, buf);
            attributes.insert(ATTR_POS, Value::int(pos.map_or(-1, to_i64)));
            attributes.insert(ATTR_LEFT, Value::int(to_i64(left)));
            attributes.insert(ATTR_BATCH, Value::int(to_i64(batch)));
            return crate::runtime::runtime_init::surface_regex_error(Ok(out));
        }
        Ok(out)
    }
}

/// Whether the routine forms of `map` / `grep` / `first` hand `source`
/// to the method form: a lazy pipe source, and a lazy `comb(Regex)`,
/// which the method form reads in one scan (`settle_regex_comb_seq`).
// Cost: O(1).
pub(crate) fn routes_to_method_form(source: &Value) -> bool {
    crate::runtime::Interpreter::is_lazy_pipe_source(source)
        || matches!(source.view(), ValueView::Seq(body)
            if body.unpulled_iterator().is_some_and(|it| is_regex_comb_iterator(&it)))
}
