//! Regex matches that leave the running scope's `$/` alone.
//!
//! `"b" ~~ /b/` sets `$/` in the scope that wrote it. A regex that is only one
//! part of a test does not: rakudo runs `Regex.ACCEPTS` from a core routine
//! there, and the `$/` it sets is that routine's. This is so for the elements
//! `.grep(/b/)` and `.first(/b/)` read, for a junction (`"b" ~~ /a/ | /b/`),
//! a list (`<a b> ~~ (/a/, /b/)`) and a Pair (`%h ~~ (k => /b/)`).

use super::super::*;

/// Whether `left ~~ right` runs a regex that is only a part of the test: an
/// eigenstate, an element or a Pair's value.
// Cost: O(1), O(n) for a matcher that is a junction or list of n values.
pub(crate) fn regex_is_part_of_match(left: &Value, right: &Value) -> bool {
    match right.view() {
        ValueView::Junction { values, .. } => values.iter().any(holds_regex),
        ValueView::Array(items, _) => items.iter().any(holds_regex),
        ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => holds_regex(value),
        _ => {
            matches!(left.view(), ValueView::Junction { .. })
                && Interpreter::is_regex_like_value(right)
        }
    }
}

/// Whether `value` is a regex, or a junction with a regex among its values.
// Cost: O(1), O(n) for a junction of n values.
fn holds_regex(value: &Value) -> bool {
    match value.view() {
        ValueView::Junction { values, .. } => values.iter().any(holds_regex),
        _ => Interpreter::is_regex_like_value(value),
    }
}

impl Interpreter {
    /// Run `test`, then put back the `$/` and captures it changed.
    // Cost: that of `test`, plus `save_match_state`.
    pub(crate) fn match_aside<T>(&mut self, test: impl FnOnce(&mut Self) -> T) -> T {
        let saved = self.save_match_state();
        let answer = test(self);
        self.restore_match_state(saved);
        answer
    }

    /// Smartmatch an element that `.grep`, `.first` and their like read
    /// against their `matcher`, without touching the caller's `$/`.
    // Cost: as `try_smart_match`, plus `save_match_state` for a regex.
    pub(crate) fn try_match_element(
        &mut self,
        item: &Value,
        matcher: &Value,
    ) -> Result<bool, RuntimeError> {
        self.match_elements(matcher, |interp| interp.try_smart_match(item, matcher))
    }

    /// Run `scan`, which matches elements against `matcher`, without touching
    /// the caller's `$/`: one save for the whole scan.
    // Cost: that of `scan`, plus `save_match_state` for a regex.
    pub(crate) fn match_elements<T>(
        &mut self,
        matcher: &Value,
        scan: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if Self::is_regex_like_value(matcher) {
            return self.match_aside(scan);
        }
        scan(self)
    }

    /// What `left ~~ right` answers: the `Match` (or Nil) of a regex, a `Bool`
    /// otherwise, a junction included.
    // Cost: as `try_smart_match`.
    pub(crate) fn smart_match_value(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        if Self::is_regex_like_value(right) && !matches!(left.view(), ValueView::Junction { .. }) {
            return self.smart_match_op(left.clone(), right.clone(), false);
        }
        Ok(Value::truth(self.try_smart_match(left, right)?))
    }

    /// [`Self::smart_match_value`] of one pair of a `Z~~`, `X~~` or `»~~»`,
    /// which leaves the caller's `$/` alone.
    // Cost: as `try_match_element`.
    pub(crate) fn match_element_value(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Result<Value, RuntimeError> {
        self.match_elements(right, |interp| interp.smart_match_value(left, right))
    }
}
