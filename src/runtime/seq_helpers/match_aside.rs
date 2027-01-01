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

/// Whether the plain string or integer `matcher` accepts the element `item`,
/// a plain value of the same type or a container of one. `None` for any other
/// pair, which `try_smart_match` answers.
// Cost: O(1), O(c) for two strings of c bytes.
pub(crate) fn literal_element_match(item: &Value, matcher: &Value) -> Option<bool> {
    match matcher.view() {
        ValueView::Str(wanted) => item.with_deref(|item| match item.view() {
            ValueView::Str(text) => Some(*text == *wanted),
            _ => None,
        }),
        ValueView::Int(wanted) => item.with_deref(|item| match item.view() {
            ValueView::Int(number) => Some(number == wanted),
            _ => None,
        }),
        _ => None,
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

    /// Smartmatch an element that an adverbed `.grep`, `.snip` and their like
    /// read against their `matcher`, without touching the caller's `$/`.
    // Cost: as `try_smart_match`, plus `save_match_state` for a regex.
    pub(crate) fn try_match_element(
        &mut self,
        item: &Value,
        matcher: &Value,
    ) -> Result<bool, RuntimeError> {
        let item = self.fetched_element(item)?;
        self.match_elements(matcher, |interp| interp.try_smart_match(&item, matcher))
    }

    /// [`Self::try_match_element`] for `.first` and a plain `.grep`, where a
    /// regex searches the text of the element.
    // Cost: as `list_element_matches`, plus `save_match_state` for a regex.
    pub(crate) fn match_element_text(
        &mut self,
        item: &Value,
        matcher: &Value,
    ) -> Result<bool, RuntimeError> {
        self.match_elements(matcher, |interp| interp.list_element_matches(item, matcher))
    }

    /// Whether the element `item` of a list matches `matcher`. A regex searches
    /// its text (rakudo's `Regex.ACCEPTS(@a)` starts a cursor on each element):
    /// a list or hash that is an element is not searched one level deeper.
    // Cost: as `try_smart_match`, plus the `Str` of a list, hash, pair or
    // object that holds elements.
    pub(crate) fn list_element_matches(
        &mut self,
        item: &Value,
        matcher: &Value,
    ) -> Result<bool, RuntimeError> {
        if let Some(answer) = literal_element_match(item, matcher) {
            return Ok(answer);
        }
        let item = &*self.fetched_element(item)?;
        match self.text_of_element(item, matcher)? {
            Some(text) => self.try_smart_match(&text, matcher),
            None => self.try_smart_match(item, matcher),
        }
    }

    /// The element `item` as a matcher or a comparison sees it: what a `Proxy`
    /// fetches.
    // Cost: O(1), plus the `FETCH` of a Proxy.
    pub(crate) fn fetched_element<'a>(
        &mut self,
        item: &'a Value,
    ) -> Result<std::borrow::Cow<'a, Value>, RuntimeError> {
        if !item.with_deref(Value::is_proxy_value) {
            return Ok(std::borrow::Cow::Borrowed(item));
        }
        let held = item.deref_container();
        self.auto_fetch_proxy(&held).map(std::borrow::Cow::Owned)
    }

    /// The text a regex `matcher` searches for the element `item`; `None` when
    /// `item` is matched as it is.
    // Cost: O(1), else the `Str` of `item`.
    fn text_of_element(
        &mut self,
        item: &Value,
        matcher: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !matches!(
            matcher.view(),
            ValueView::Regex(_) | ValueView::RegexWithAdverbs(_)
        ) {
            return Ok(None);
        }
        let item = item.with_deref(Value::clone);
        let searched_deeper = match item.view() {
            ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_)
            | ValueView::Hash(_)
            | ValueView::Pair(..)
            | ValueView::ValuePair(..) => true,
            // The string or the role mixed in answers, not the value's own
            // characters as for `~~`; a plain allomorph has just the one text.
            ValueView::Mixin(inner, mixins) => inner.is_str_value() || mixins.len() > 1,
            _ => crate::runtime::cool_type_object_gate::holds_elements(&item),
        };
        if !searched_deeper {
            return Ok(None);
        }
        self.call_method_with_values(item, "Str", Vec::new()).map(Some)
    }

    /// Whether a regex finds one of `items`, elements of the left side of a
    /// `~~`; `$/` is cleared when it finds none.
    // Cost: O(n) times `list_element_matches`, n = items up to the first match.
    pub(super) fn regex_finds_element(
        &mut self,
        items: impl IntoIterator<Item = Value>,
        regex: &Value,
        err: &mut Option<RuntimeError>,
    ) -> bool {
        for item in items {
            // A string is searched itself, whatever is mixed into it.
            let own = matches!(item.view(), ValueView::Mixin(..));
            let found = if own {
                self.try_smart_match(&item, regex)
            } else {
                self.list_element_matches(&item, regex)
            };
            match found {
                Ok(true) => return true,
                Ok(false) => {}
                Err(e) => {
                    err.get_or_insert(e);
                    return false;
                }
            }
        }
        self.clear_match_state();
        false
    }

    /// What a regex searches for the object `left` of a class that derives from
    /// `Array` or `Hash`: what its own `iterator` or `keys` gives, else the
    /// elements it holds.
    // Cost: O(1) plus a user method's call.
    pub(super) fn searched_elements(&mut self, left: &Value) -> Result<Value, RuntimeError> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = left.view()
        else {
            return Ok(left.clone());
        };
        let (held, method) = {
            let map = attributes.as_map();
            match map.get(crate::symbol::wk::array_storage()) {
                Some(array) => (Some(array.clone()), "iterator"),
                None => (map.get(crate::symbol::wk::hash_storage()).cloned(), "keys"),
            }
        };
        if self.has_user_method(class_name.as_str(), method) {
            let own = self.call_method_with_values(left.clone(), method, Vec::new())?;
            let own = if method == "iterator" {
                self.try_native_seq_construct(&[own])
            } else {
                own
            };
            return self.call_method_with_values(own, "Array", Vec::new());
        }
        Ok(held.unwrap_or(Value::NIL))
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
