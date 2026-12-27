//! A Range whose endpoint is a user object doing `Real` (#20783).
//!
//! rakudo keeps the object as the endpoint (`(^$l).raku` is
//! `0..^EC.new(n => 2)`) and iterates through its numeric value: the start
//! is the object itself, each `.succ` is `.Bridge + 1`, and the end test
//! compares against the end object's `.Bridge`. The pure range expansion
//! (`value::to_list`) cannot call the object's `Bridge`, so the VM reads both
//! bounds here and expands the numeric range they span.

use super::*;

impl Interpreter {
    /// Whether `value` is a Range with a user-object endpoint.
    // Cost: O(1).
    #[inline]
    pub(crate) fn is_object_endpoint_range(value: &Value) -> bool {
        // Tag-probed first: string contexts ask this of every `~$/` in
        // grammar-action code, and `view()` would materialize a lazy Match.
        if value.is_lazy_match_value() {
            return false;
        }
        matches!(value.view(), ValueView::GenericRange { start, end, .. }
            if matches!(start.view(), ValueView::Instance { .. })
                || matches!(end.view(), ValueView::Instance { .. }))
    }

    /// The Range with a user-object endpoint that `value` holds, seen
    /// through a container or an item (`my $r = $a .. $b`); `None` for any
    /// other value.
    // Cost: O(1).
    pub(crate) fn object_endpoint_range_in(value: &Value) -> Option<Value> {
        let value = value.deref_container();
        let inner = match value.view() {
            ValueView::Scalar(inner) => inner.clone(),
            _ => value,
        };
        Self::is_object_endpoint_range(&inner).then_some(inner)
    }

    /// Whether `value` is an instance of a user class doing `Real`. A
    /// built-in class (`Duration`, `Date`) keeps the pure range paths.
    // Cost: O(r), r = roles of the class.
    pub(crate) fn is_real_object(&mut self, value: &Value) -> bool {
        match value.view() {
            ValueView::Instance { class_name, .. }
                if crate::builtin_types::catalog::builtin_type_info(class_name.as_str())
                    .is_none() =>
            {
                self.is_real_role_object(value)
            }
            _ => false,
        }
    }

    /// The elements of a Range whose endpoint is an object doing `Real`, as a
    /// List; `None` for any other value, or when a bound is not finite (the
    /// unbounded-range paths handle those).
    // Cost: O(n), n = elements of the range, plus one `.Bridge` call per
    // object endpoint.
    pub(super) fn object_endpoint_range_list(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::GenericRange {
            start, excl_start, ..
        } = value.view()
        else {
            return Ok(None);
        };
        let Some(numeric) = self.object_endpoint_range_bridged(value)? else {
            return self.succ_object_range_list(value);
        };
        let finite = match numeric.view() {
            ValueView::GenericRange {
                start: low,
                end: high,
                ..
            } => low.to_f64().is_finite() && high.to_f64().is_finite(),
            _ => false,
        };
        if !finite {
            return Ok(None);
        }
        let start_obj = self.is_real_object(start);
        let mut items = crate::value::to_list::value_to_list(&numeric);
        // The start object itself is the first element; its successors are
        // numeric (`Real.succ` is `.Bridge + 1`).
        if start_obj
            && !excl_start
            && let Some(first) = items.first_mut()
        {
            *first = start.as_ref().clone();
        }
        Ok(Some(Value::array(items)))
    }

    /// The elements of a Range between two user objects that do not do
    /// `Real`, as rakudo's generic Range iterator yields them: the start,
    /// then `.succ` while the value is not `after` the end (`before` it, for
    /// an excluded end). The core `cmp` those tests use compares such objects
    /// by their string values, so the walk reads `.Str` of each element.
    /// `None` unless both endpoints are user objects (NepaliDateTime's
    /// `Date.new(...) .. Date.new(...)`, #22966).
    // Cost: O(n) method calls, n = elements of the range (capped at
    // `MAX_RANGE_EXPAND`, where rakudo would iterate forever).
    fn succ_object_range_list(&mut self, value: &Value) -> Result<Option<Value>, RuntimeError> {
        let ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } = value.view()
        else {
            return Ok(None);
        };
        let user_object = |v: &Value| {
            matches!(v.view(), ValueView::Instance { class_name, .. }
                if crate::builtin_types::catalog::builtin_type_info(class_name.as_str()).is_none())
        };
        if !user_object(start) || !user_object(end) {
            return Ok(None);
        }
        let (start, end) = (start.as_ref().clone(), end.as_ref().clone());
        let end_key = self.stringify_value(end)?;
        let mut current = if excl_start {
            self.try_compiled_method_or_interpret(start, "succ", vec![])?
        } else {
            start
        };
        let mut items = Vec::new();
        while (items.len() as i64) < crate::value::to_list::MAX_RANGE_EXPAND {
            let key = self.stringify_value(current.clone())?;
            let within = if excl_end {
                key < end_key
            } else {
                key <= end_key
            };
            if !within {
                break;
            }
            let next = self.try_compiled_method_or_interpret(current.clone(), "succ", vec![])?;
            items.push(current);
            current = next;
        }
        Ok(Some(Value::array(items)))
    }

    /// `value` as a string context reads it: a Range with an endpoint object
    /// doing `Real` is its elements (`Range.Str` joins them, so `~(0..$obj)`
    /// is `0 1 2`, #20942); every other value is returned unchanged. The one
    /// expansion behind prefix `~`, interpolation, infix `~` and the string
    /// operators, and `put`/`print`.
    // Cost: O(1) for any other value; otherwise as `object_endpoint_range_list`.
    pub(crate) fn object_endpoint_range_for_str(
        &mut self,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        if !Self::is_object_endpoint_range(&value) {
            return Ok(value);
        }
        Ok(self.object_endpoint_range_list(&value)?.unwrap_or(value))
    }

    /// The numeric Range that a Range with an endpoint object doing `Real`
    /// spans: each object endpoint replaced by its `.Bridge`, the
    /// exclusivity kept. `None` for any other value, or when a bridged bound
    /// is not numeric.
    // Cost: O(r) plus one `.Bridge` call per object endpoint, r = roles of
    // the endpoint classes.
    pub(super) fn object_endpoint_range_bridged(
        &mut self,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let ValueView::GenericRange {
            start,
            end,
            excl_start,
            excl_end,
        } = value.view()
        else {
            return Ok(None);
        };
        let start_obj = self.is_real_object(start);
        let end_obj = self.is_real_object(end);
        if !start_obj && !end_obj {
            return Ok(None);
        }
        let low = self.range_endpoint_bridge(start, start_obj)?;
        let high = self.range_endpoint_bridge(end, end_obj)?;
        if !low.is_numeric() || !high.is_numeric() {
            return Ok(None);
        }
        Ok(Some(Value::generic_range(low, high, excl_start, excl_end)))
    }

    /// A method called on a Range with an endpoint object doing `Real` sees
    /// the range's elements, except the methods that describe the range
    /// itself (its bounds, its spelling, its type).
    // Cost: O(1) for any other receiver; O(n) for such a range, n = its
    // elements.
    pub(super) fn object_endpoint_range_receiver(
        &mut self,
        receiver_idx: usize,
        method: Symbol,
    ) -> Result<(), RuntimeError> {
        if !Self::is_object_endpoint_range(&self.stack[receiver_idx]) {
            return Ok(());
        }
        // `Range.ACCEPTS` and `Range.int-bounds` read the endpoints' numeric
        // values.
        if matches!(method.as_str(), "ACCEPTS" | "int-bounds") {
            let range = self.stack[receiver_idx].clone();
            if method.as_str() == "int-bounds" && !self.object_endpoints_have_ints(&range)? {
                // A range that has none either.
                let nan = Value::num(f64::NAN);
                self.stack[receiver_idx] = Value::generic_range(nan.clone(), nan, false, false);
            } else if let Some(bridged) = self.object_endpoint_range_bridged(&range)? {
                self.stack[receiver_idx] = bridged;
            }
            return Ok(());
        }
        if matches!(
            method.as_str(),
            "raku"
                | "perl"
                | "gist"
                | "WHAT"
                | "WHO"
                | "HOW"
                | "WHICH"
                | "WHERE"
                | "WHY"
                | "VAR"
                | "min"
                | "max"
                | "minmax"
                | "bounds"
                | "excludes-min"
                | "excludes-max"
                | "infinite"
                | "is-int"
                | "ACCEPTS"
                | "Range"
                | "clone"
                | "new"
                | "rand"
                | "isa"
                | "does"
                | "can"
                | "defined"
                | "item"
        ) {
            return Ok(());
        }
        let range = self.stack[receiver_idx].clone();
        if let Some(items) = self.object_endpoint_range_list(&range)? {
            self.stack[receiver_idx] = items;
        }
        Ok(())
    }

    /// Whether every object endpoint of `range` answers `.Int` with an `Int`. A
    /// Failure it answers instead is handled: the range has no integer bounds.
    // Cost: O(1) plus one `.Int` call per object endpoint.
    fn object_endpoints_have_ints(&mut self, range: &Value) -> Result<bool, RuntimeError> {
        let ValueView::GenericRange { start, end, .. } = range.view() else {
            return Ok(true);
        };
        for endpoint in [start, end] {
            if !self.is_real_object(endpoint) {
                continue;
            }
            let int =
                self.try_compiled_method_or_interpret(endpoint.as_ref().clone(), "Int", vec![])?;
            if let ValueView::Instance { class_name, id, .. } = int.view()
                && class_name == crate::sym!("Failure")
            {
                crate::value::mark_failure_handled(id);
                return Ok(false);
            }
            if !self.type_matches_value("Int", &int) {
                return Ok(false);
            }
        }
        Ok(true)
    }

    // Cost: O(1) plus the object's `Bridge`.
    fn range_endpoint_bridge(
        &mut self,
        endpoint: &Value,
        is_object: bool,
    ) -> Result<Value, RuntimeError> {
        if is_object {
            self.try_compiled_method_or_interpret(endpoint.clone(), "Bridge", vec![])
        } else {
            Ok(endpoint.clone())
        }
    }
}
