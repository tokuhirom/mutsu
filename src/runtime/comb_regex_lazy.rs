//! A lazy `Str.comb(Regex)` (#9929, ADR-0119 §3): the Seq finds its matches
//! as it is pulled, so `("a" x 2_000_000).comb(/a/).head(2)` scans two
//! matches' worth of the subject, not all of it.
//!
//! The Seq's source is a [`SeqSource::Iterator`](crate::value::SeqSource)
//! over a built-in `RegexCombIterator` instance, driven natively the way
//! `Seq.from-loop`'s `FromLoopIterator` is: each pull resumes the regex scan
//! where the previous one stopped (`Interpreter::regex_find_all_from`). A
//! full read (`.elems`, `.join`, a `for` loop) is one pull of everything, the
//! same single engine walk the eager comb made.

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

const ATTR_TEXT: &str = "rc_text";
const ATTR_PATTERN: &str = "rc_pattern";
const ATTR_POS: &str = "rc_pos";
const ATTR_LEFT: &str = "rc_left";

/// A Seq over the matches of `pattern` in `text`, at most `limit` of them,
/// found as the Seq is pulled.
// Cost: O(1); nothing is matched until the Seq is pulled.
pub(crate) fn lazy_comb_regex_seq(text: Arc<StrBody>, pattern: String, limit: usize) -> Value {
    let mut attrs = std::collections::HashMap::new();
    attrs.insert(ATTR_TEXT.to_string(), Value::str_shared(text));
    attrs.insert(ATTR_PATTERN.to_string(), Value::str(pattern));
    attrs.insert(ATTR_POS.to_string(), Value::int(0));
    attrs.insert(
        ATTR_LEFT.to_string(),
        Value::int(i64::try_from(limit).unwrap_or(i64::MAX)),
    );
    let iterator = Value::make_instance(Symbol::intern(REGEX_COMB_ITERATOR), attrs);
    Value::seq_deferred(crate::value::SeqSource::Iterator(iterator))
}

/// Whether `iterator` is a lazy `comb(Regex)`'s iterator.
// Cost: O(1).
pub(crate) fn is_regex_comb_iterator(iterator: &Value) -> bool {
    matches!(iterator.view(), ValueView::Instance { class_name, .. }
        if class_name == crate::sym!("RegexCombIterator"))
}

impl Interpreter {
    /// Pull up to `limit` more matches from a `RegexCombIterator`, resuming
    /// the scan where the last pull stopped. An ended iterator yields nothing.
    // Cost: O(n) to decode the subject's chars (n = its length) plus the
    // engine's scan up to the `limit`-th match; O(p) more to slice a
    // non-ASCII subject (p = chars up to the last match).
    pub(crate) fn pull_regex_comb(
        &mut self,
        iterator: &Value,
        limit: usize,
    ) -> Result<Vec<Value>, RuntimeError> {
        let ValueView::Instance { attributes, .. } = iterator.view() else {
            return Ok(Vec::new());
        };
        let (text, pattern, pos, left) = {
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
                Some(ValueView::Int(n)) => usize::try_from(n).unwrap_or(0),
                _ => 0,
            };
            (text, pattern, int_of(ATTR_POS), int_of(ATTR_LEFT))
        };
        let want = limit.min(left);
        if want == 0 {
            return Ok(Vec::new());
        }
        let spans = self.regex_find_all_from(&pattern, text.as_str(), pos, want);
        // Resume after the last match, one char further after an empty one,
        // as the eager scan does. A short pull means the subject ran out.
        let next_pos = match spans.last() {
            Some(&(start, end)) if spans.len() == want => {
                if end > start {
                    end
                } else {
                    start + 1
                }
            }
            _ => usize::MAX,
        };
        let next_left = if next_pos == usize::MAX {
            0
        } else {
            left - spans.len()
        };
        let items = Self::char_span_strs(&text, &spans);
        attributes.insert(
            ATTR_POS,
            Value::int(i64::try_from(next_pos).unwrap_or(i64::MAX)),
        );
        attributes.insert(
            ATTR_LEFT,
            Value::int(i64::try_from(next_left).unwrap_or(0)),
        );
        Ok(items)
    }
}
