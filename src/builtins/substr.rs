//! Pure (engine-agnostic) `substr` fast-path slice.
//!
//! The simple `substr` case — a non-negative integer start with an optional
//! non-negative integer length — is a pure character slice. It was copied four
//! times across the native layer (`native_method_1arg`/`native_method_2arg` for
//! the `.substr` method, and the 2-/3-arg `substr` function in
//! `builtins::functions`). This collapses those copies into one shared
//! [`native_substr_slice`].
//!
//! Anything that needs interpreter state — a negative / `WhateverCode` start or
//! length (`substr(*-3, *-1)`), a `Range` argument (`substr(2..5)`), or an
//! out-of-range start (which must produce a `Failure` wrapping `X::OutOfRange`)
//! — stays in the interpreter's `dispatch_substr`. This helper returns `None`
//! for all of those so the caller defers, exactly as the four copies did.

use crate::builtins::grapheme_index::str_and_index;
use crate::value::{RuntimeError, StrBody, Value, ValueView};

/// Pure `substr` slice for a non-negative integer `start` and optional
/// non-negative integer `len`. Returns `None` (defer to the interpreter) when
/// `start`/`len` is negative or non-`Int`, or when `start` is past the end (the
/// interpreter then returns a `Failure`).
///
/// Cost: O(k) amortized, k = chars returned: the invocant is borrowed and the
/// start is resolved through its cached grapheme index (built in O(n) on first
/// use, `grapheme_index`).
pub(crate) fn native_substr_slice(
    target: &Value,
    start: &Value,
    len: Option<&Value>,
) -> Option<Result<Value, RuntimeError>> {
    let start = match start.view() {
        ValueView::Int(i) if i >= 0 => i as usize,
        ValueView::Int(_) => return None, // negative: let the interpreter handle
        _ => return None,
    };
    let len = match len.map(Value::view) {
        Some(ValueView::Int(i)) if i >= 0 => Some(i as usize),
        Some(ValueView::Int(_)) => return None, // negative length
        Some(ValueView::Whatever) => None,      // `*`: to the end
        Some(_) => return None,                 // WhateverCode / Num / etc.
        None => None,
    };

    // O(len) once the invocant's grapheme index is cached, not O(n) (#9140).
    let (text, idx) = str_and_index(target);
    if start > idx.len() {
        return None; // out-of-range: the interpreter returns a Failure
    }
    let len = len.unwrap_or(usize::MAX).min(idx.len() - start);
    let (b0, b1) = idx.byte_range(&text, start, len);
    // The result shares the invocant's buffer (`StrBody::slice_of`).
    Some(Ok(Value::str_from_body(StrBody::slice_of(&text, b0, b1))))
}
