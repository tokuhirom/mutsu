//! A Capture's positional subscript reads its positional part (#20525).
//!
//! raku's `Capture.AT-POS` and every slice form of `$c[...]` address the
//! Capture's `.list`: `\(1, 2, 3)[*-1]` is `3`, `[1..2]` is `(2 3)`, `[*]`
//! is `(1 2 3)`. Only the `(Capture, Int)` shape had an arm of its own, so a
//! `WhateverCode`, `Range` or list subscript treated the Capture as a
//! one-element value (Getopt::Advance's `&!callback(c.[* - 1])` passed the
//! Capture itself on).

use super::*;

/// The element at `i` of a Capture's `positional` arguments when it is an
/// ordinary value or a variable that holds one: what the List of them answers
/// (`ArrayData::plain_positional_read`). `None` leaves the read to the general
/// path.
// Cost: O(1).
pub(super) fn plain_capture_element(positional: &[Value], i: i64) -> Option<Value> {
    let value = positional.get(usize::try_from(i).ok()?)?.deref_container();
    let ordinary = !(value.is_proxy_value()
        || value.is_container_ref()
        || value.is_varref()
        || value.is_nil()
        || value.is_package_value()
        || matches!(value.view(), ValueView::HashEntryRef { .. }));
    ordinary.then_some(value)
}

/// The List a positional subscript of `target` addresses when `target` is
/// a (possibly itemized) Capture: its positional arguments.
// Cost: O(p), p = the Capture's positional arguments (copied into the List).
pub(super) fn capture_positional_receiver(target: &Value) -> Option<Value> {
    let ValueView::Capture { positional, .. } = target.descalarize().view() else {
        return None;
    };
    Some(Value::array(positional.clone()))
}
