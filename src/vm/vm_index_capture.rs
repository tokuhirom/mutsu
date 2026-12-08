//! A Capture's positional subscript reads its positional part (#20525).
//!
//! raku's `Capture.AT-POS` and every slice form of `$c[...]` address the
//! Capture's `.list`: `\(1, 2, 3)[*-1]` is `3`, `[1..2]` is `(2 3)`, `[*]`
//! is `(1 2 3)`. Only the `(Capture, Int)` shape had an arm of its own, so a
//! `WhateverCode`, `Range` or list subscript treated the Capture as a
//! one-element value (Getopt::Advance's `&!callback(c.[* - 1])` passed the
//! Capture itself on).

use super::*;

impl Interpreter {
    /// The List a positional subscript of `target` addresses when `target` is
    /// a (possibly itemized) Capture: its positional arguments.
    // Cost: O(p), p = the Capture's positional arguments (copied into the List).
    pub(super) fn capture_positional_receiver(target: &Value) -> Option<Value> {
        let ValueView::Capture { positional, .. } = target.descalarize().view() else {
            return None;
        };
        Some(Value::array(positional.clone()))
    }
}
