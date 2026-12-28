use super::super::*;

impl Interpreter {
    /// Get raw bounds of a range as f64 (NOT adjusted for exclusivity). The
    /// compact kinds write an open end as `i64::MAX`, an open start as
    /// `i64::MIN`.
    // Cost: O(1) for numeric ends, O(n) for strings, n = their length.
    pub(crate) fn range_raw_bounds_f64(v: &Value) -> (f64, f64) {
        match v.view() {
            ValueView::Range(a, b)
            | ValueView::RangeExcl(a, b)
            | ValueView::RangeExclStart(a, b)
            | ValueView::RangeExclBoth(a, b) => (
                if a == i64::MIN { f64::NEG_INFINITY } else { a as f64 },
                if b == i64::MAX { f64::INFINITY } else { b as f64 },
            ),
            ValueView::GenericRange { start, end, .. } => {
                let s = match start.as_ref().view() {
                    ValueView::Whatever | ValueView::HyperWhatever => f64::NEG_INFINITY,
                    _ => start.to_f64(),
                };
                let e = match end.as_ref().view() {
                    ValueView::Whatever | ValueView::HyperWhatever => f64::INFINITY,
                    _ => end.to_f64(),
                };
                (s, e)
            }
            _ => (0.0, 0.0),
        }
    }

    /// Get exclusivity flags for a range: (start_val, end_val, excl_start, excl_end).
    pub(crate) fn range_exclusivity(v: &Value) -> (f64, f64, bool, bool) {
        match v.view() {
            ValueView::Range(a, b) => (a as f64, b as f64, false, false),
            ValueView::RangeExcl(a, b) => (a as f64, b as f64, false, true),
            ValueView::RangeExclStart(a, b) => (a as f64, b as f64, true, false),
            ValueView::RangeExclBoth(a, b) => (a as f64, b as f64, true, true),
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let s = match start.as_ref().view() {
                    ValueView::Whatever | ValueView::HyperWhatever => f64::NEG_INFINITY,
                    _ => start.to_f64(),
                };
                let e = match end.as_ref().view() {
                    ValueView::Whatever | ValueView::HyperWhatever => f64::INFINITY,
                    _ => end.to_f64(),
                };
                (s, e, excl_start, excl_end)
            }
            _ => (0.0, 0.0, false, false),
        }
    }


    /// Check if a range has string endpoints.
    pub(crate) fn range_has_string_endpoints(v: &Value) -> bool {
        match v.view() {
            ValueView::GenericRange { start, end, .. } => {
                matches!(start.as_ref().view(), ValueView::Str(_))
                    || matches!(end.as_ref().view(), ValueView::Str(_))
            }
            _ => false,
        }
    }

    /// Get raw string bounds of a range.
    pub(crate) fn range_raw_string_bounds(v: &Value) -> (String, String) {
        match v.view() {
            ValueView::GenericRange { start, end, .. } => {
                (start.to_string_value(), end.to_string_value())
            }
            ValueView::Range(a, b) => (a.to_string(), b.to_string()),
            ValueView::RangeExcl(a, b) => (a.to_string(), b.to_string()),
            ValueView::RangeExclStart(a, b) => (a.to_string(), b.to_string()),
            ValueView::RangeExclBoth(a, b) => (a.to_string(), b.to_string()),
            _ => (String::new(), String::new()),
        }
    }


    /// `Range ~~ Range`: whether `l` lies inside `r`. A bound `r` excludes must
    /// be excluded by `l` too, or lie strictly inside. NaN is inside nothing,
    /// but the Rat `0/0` is no smaller than -Inf and no greater than Inf.
    // Cost: O(1) for numeric endpoints, O(n) for strings, n = their length.
    pub(crate) fn range_in_range(l: &Value, r: &Value) -> bool {
        let (_, _, l_es, l_ee) = Self::range_exclusivity(l);
        let (_, _, r_es, r_ee) = Self::range_exclusivity(r);
        // The kind of the first endpoint decides how both are compared: an open
        // end is the number `Inf` then, whose text is before that of a letter.
        if matches!(range_raw_endpoints(r).0.view(), ValueView::Str(_)) {
            let (l_min, l_max) = range_text_bounds(l);
            let (r_min, r_max) = range_text_bounds(r);
            return (l_min > r_min || (l_min == r_min && (l_es || !r_es)))
                && (l_max < r_max || (l_max == r_max && (l_ee || !r_ee)));
        }
        // A last endpoint that is no number compares with none.
        if !is_numeric_text(&range_raw_endpoints(r).1) {
            return false;
        }
        // A string that is no number compares with no numeric bound.
        if Self::range_has_string_endpoints(l) {
            let (start, end) = range_raw_endpoints(l);
            if !is_numeric_text(&start) || !is_numeric_text(&end) {
                return false;
            }
        }
        if let Some(inside) = crate::builtins::arith::range::exact_range_in_range(l, r) {
            return inside;
        }
        let (l_min, l_max) = Self::range_raw_bounds_f64(l);
        let (r_min, r_max) = Self::range_raw_bounds_f64(r);
        let (l_start, l_end) = range_raw_endpoints(l);
        let zero_by_zero = |v: &Value| {
            matches!(v.view(), ValueView::Rat(0, 0) | ValueView::FatRat(0, 0))
        };
        (l_min > r_min
            || (l_min == r_min && (l_es || !r_es))
            || (r_min == f64::NEG_INFINITY && zero_by_zero(&l_start)))
            && (l_max < r_max
                || (l_max == r_max && (l_ee || !r_ee))
                || (r_max == f64::INFINITY && zero_by_zero(&l_end)))
    }

    /// `Range ~~ Numeric`: whether the range has `count` elements.
    // Cost: O(1) for numeric endpoints, O(e) for a string range, e = elements.
    pub(crate) fn range_count_equals(range: &Value, count: &Value) -> bool {
        Self::range_count(range) == count.to_f64()
    }

    /// The number of elements of `range`, `Inf` when it has no end.
    // Cost: O(1) for numeric endpoints, O(e) for a string range, e = elements.
    fn range_count(range: &Value) -> f64 {
        if Self::range_has_string_endpoints(range)
            && !crate::builtins::methods_0arg::is_infinite_range(range)
        {
            value_to_list(range).len() as f64
        } else {
            Self::range_elems_f64(range).max(0.0)
        }
    }

    /// The number `range` is as an operand: its number of elements, `Inf` when
    /// it has no end.
    // Cost: as `range_count`.
    pub(crate) fn range_as_number(range: &Value) -> Value {
        let count = Self::range_count(range);
        if count.is_finite() {
            Value::int(count as i64)
        } else {
            Value::num(count)
        }
    }

    /// The one `[ ]` index a Range in a `$` container stands for: its number
    /// of elements. One without an end has none.
    // Cost: as `range_count`.
    pub(crate) fn itemized_range_index(range: &Value) -> Result<Value, RuntimeError> {
        let count = Self::range_count(range);
        if count.is_finite() {
            return Ok(Value::int(count as i64));
        }
        let failure = crate::builtins::method_table::scalars::coerce::cannot_convert_to_int_failure(
            &Value::num(count),
            count,
        );
        Self::unhandled_failure_error(&failure).map(|()| Value::NIL)
    }

    /// Compute element count of a range as f64.
    ///
    /// A `GenericRange` first tries an exact `BigInt` subtraction of its
    /// endpoints before falling back to `f64`: converting each endpoint to
    /// `f64` independently (the old approach) rounds both to the *same*
    /// float once their magnitude exceeds `f64`'s 52-bit mantissa (e.g. two
    /// `BigInt`s around `2**70`, 10 apart), collapsing a genuinely non-zero
    /// difference to zero (see #8591).
    ///
    /// A range of strings is counted by walking it: `"1".."10"` has one
    /// element.
    // Cost: O(1), O(e) for a string range, e = elements.
    pub(crate) fn range_elems_f64(v: &Value) -> f64 {
        if Self::range_has_string_endpoints(v)
            && !crate::builtins::methods_0arg::is_infinite_range(v)
        {
            return value_to_list(v).len() as f64;
        }
        match v.view() {
            ValueView::Range(a, b) => {
                if b == i64::MAX || a == i64::MIN {
                    f64::INFINITY
                } else {
                    (b - a + 1) as f64
                }
            }
            ValueView::RangeExcl(a, b) => {
                if b == i64::MAX || a == i64::MIN {
                    f64::INFINITY
                } else {
                    (b - a) as f64
                }
            }
            ValueView::RangeExclStart(a, b) => {
                if b == i64::MAX || a == i64::MIN {
                    f64::INFINITY
                } else {
                    (b - a) as f64
                }
            }
            ValueView::RangeExclBoth(a, b) => {
                if b == i64::MAX || a == i64::MIN {
                    f64::INFINITY
                } else {
                    (b - a - 1) as f64
                }
            }
            ValueView::GenericRange {
                start,
                end,
                excl_start,
                excl_end,
            } => {
                let adj = if excl_start { 1.0 } else { 0.0 } + if excl_end { 1.0 } else { 0.0 };
                if let (Some(s), Some(e)) = (
                    range_endpoint_as_bigint(start.as_ref()),
                    range_endpoint_as_bigint(end.as_ref()),
                ) {
                    let count = e - s + 1;
                    return num_traits::ToPrimitive::to_f64(&count).unwrap_or(0.0) - adj;
                }
                // The elements are `first`, `first + 1`, ... up to `end`, so a
                // fractional endpoint counts whole steps: `1..^5.5` is 1..5,
                // five elements, not `5.5 - 1 + 1 - 1`.
                let first = start.to_f64() + if excl_start { 1.0 } else { 0.0 };
                let e = end.to_f64();
                if e.is_infinite() || first.is_infinite() {
                    return e - first;
                }
                let span = e - first;
                if span < 0.0 {
                    return 0.0;
                }
                let steps = span.floor();
                if excl_end && steps == span {
                    steps
                } else {
                    steps + 1.0
                }
            }
            _ => 0.0,
        }
    }

    /// Check if a value is contained within a range.
    // Cost: O(1) for numeric ends; O(n) for a string range, n = chars of the
    // endpoints and the value.
    pub(crate) fn value_in_range(val: &Value, range: &Value) -> bool {
        if let Some(inside) = crate::builtins::arith::range::exact_in_range(range, val) {
            return inside;
        }
        // `cmp` has no number for these: they are ordered by their text.
        // So is a `Version` among ends of another type.
        let version_end = |bound: &Value| matches!(bound.view(), ValueView::Version { .. });
        let version_among_others = matches!(val.view(), ValueView::Version { .. })
            && !matches!(range.view(), ValueView::GenericRange { start, end, .. }
                if version_end(start) || version_end(end));
        if matches!(val.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
            || val.is_quanthash()
            || version_among_others
        {
            let (_, _, after_start, before_end) = Self::range_exclusivity(range);
            let (start, end) = match range.view() {
                ValueView::Range(a, b)
                | ValueView::RangeExcl(a, b)
                | ValueView::RangeExclStart(a, b)
                | ValueView::RangeExclBoth(a, b) => (Value::int(a), Value::int(b)),
                _ => range_raw_endpoints(range),
            };
            let open = |bound: &Value| {
                matches!(bound.view(), ValueView::Whatever | ValueView::HyperWhatever)
                    || matches!(bound.view(), ValueView::Num(end) if end.is_infinite())
                    || matches!(bound.view(), ValueView::Int(i64::MAX | i64::MIN))
            };
            let order = |bound: &Value| match bound.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => {
                    crate::value::compare::compare_values(val, bound)
                }
                _ => val.to_string_value().cmp(&bound.to_string_value()) as i32,
            };
            return (open(&start) || order(&start) >= i32::from(after_start))
                && (open(&end) || order(&end) <= -i32::from(before_end));
        }

        let (r_min, r_max) = Self::range_raw_bounds_f64(range);
        let (_, _, r_es, r_ee) = Self::range_exclusivity(range);

        // `cmp` puts a type object after `-Inf` and before anything else.
        if let ValueView::Package(name) = val.view() {
            return r_min == f64::NEG_INFINITY && name != crate::sym!("Mu");
        }

        // A range of `Version`s orders by `Version` comparison, not by the
        // numeric value of its endpoints (`v0.1 ~~ v1..v2` is False).
        if let ValueView::Version { .. } = val.view() {
            let (r_start, r_end) = range_raw_endpoints(range);
            let is_open = |b: &Value| {
                matches!(b.view(), ValueView::Whatever | ValueView::HyperWhatever)
            };
            if matches!(r_start.view(), ValueView::Version { .. })
                || matches!(r_end.view(), ValueView::Version { .. })
            {
                let cmp = |bound: &Value| -> Option<std::cmp::Ordering> {
                    match (val.view(), bound.view()) {
                        (
                            ValueView::Version { parts: ap, plus: a_plus, minus: a_minus, .. },
                            ValueView::Version { parts: bp, plus: b_plus, minus: b_minus, .. },
                        ) => Some(crate::value::version_cmp::version_cmp(
                            ap, a_plus, a_minus, bp, b_plus, b_minus,
                        )),
                        _ => None,
                    }
                };
                let min_ok = is_open(&r_start)
                    || cmp(&r_start).is_some_and(|o| if r_es { o.is_gt() } else { o.is_ge() });
                let max_ok = is_open(&r_end)
                    || cmp(&r_end).is_some_and(|o| if r_ee { o.is_lt() } else { o.is_le() });
                return min_ok && max_ok;
            }
        }

        // For string ranges, compare strings
        if Self::range_has_string_endpoints(range) {
            let v_str = val.to_string_value();
            let (r_start, r_end) = range_raw_endpoints(range);
            let start_is_whatever = match r_start.view() {
                ValueView::Whatever | ValueView::HyperWhatever => true,
                ValueView::Num(n) => n == f64::NEG_INFINITY,
                _ => false,
            };
            let end_is_whatever = match r_end.view() {
                ValueView::Whatever | ValueView::HyperWhatever => true,
                ValueView::Num(n) => n == f64::INFINITY,
                _ => false,
            };
            let (r_min_s, r_max_s) = Self::range_raw_string_bounds(range);
            let min_ok = if start_is_whatever {
                true
            } else if r_es {
                v_str > r_min_s
            } else {
                v_str >= r_min_s
            };
            let max_ok = if end_is_whatever {
                true
            } else if r_ee {
                v_str < r_max_s
            } else {
                v_str <= r_max_s
            };
            return min_ok && max_ok;
        }

        // Handle Complex values: if imaginary part is negligible, use real part
        if let ValueView::Complex(re, im) = val.view() {
            // Raku converts Complex to Real only if imaginary part is zero
            // (or very close to zero due to floating point)
            if im == 0.0 || im.abs() < f64::EPSILON {
                let v = re;
                let min_ok = if r_es { v > r_min } else { v >= r_min };
                let max_ok = if r_ee { v < r_max } else { v <= r_max };
                return min_ok && max_ok;
            } else {
                return false;
            }
        }

        // A big rational against whole-number bounds is compared exactly: its
        // nearest double can land on the bound (`4.99...9 ~~ 0..^5`, 44 nines).
        if let ValueView::BigRat(n, d) = val.view()
            && !num_traits::Zero::is_zero(d)
        {
            let cmp_bound = |bound: f64| -> Option<std::cmp::Ordering> {
                if !bound.is_finite() || bound.fract() != 0.0 || bound.abs() >= 9.0e15 {
                    return None;
                }
                let scaled = num_bigint::BigInt::from(bound as i64) * d;
                // d > 0 for a normalized BigRat, so the order of n/d vs bound is that of n vs bound*d.
                Some(if d.sign() == num_bigint::Sign::Minus {
                    scaled.cmp(n)
                } else {
                    n.cmp(&scaled)
                })
            };
            if let (Some(lo), Some(hi)) = (cmp_bound(r_min), cmp_bound(r_max)) {
                let min_ok = if r_es { lo.is_gt() } else { lo.is_ge() };
                let max_ok = if r_ee { hi.is_lt() } else { hi.is_le() };
                return min_ok && max_ok;
            }
        }

        // `Range.ACCEPTS` compares a list's or hash's `.Numeric`, its element
        // count, the one numification `coerce_to_numeric` gives every numeric
        // operator (#17915). (A QuantHash takes rakudo's own path, not this.)
        let v = match val.view() {
            ValueView::Array(..) | ValueView::Seq(..) | ValueView::Hash(..) => {
                crate::value::radix_numeric::coerce_to_numeric(val.clone()).to_f64()
            }
            ValueView::Str(_) if !is_numeric_text(val) => return false,
            _ => val.to_f64(),
        };
        let min_ok = if r_es { v > r_min } else { v >= r_min };
        let max_ok = if r_ee { v < r_max } else { v <= r_max };
        min_ok && max_ok
    }
}

/// The texts of a range's endpoints, an open one being `-Inf` or `Inf`.
// Cost: O(n), n = their length.
fn range_text_bounds(range: &Value) -> (String, String) {
    let ValueView::GenericRange { start, end, .. } = range.view() else {
        let (start, end) = Interpreter::range_raw_string_bounds(range);
        let open = |text: String, limit: i64, name: &str| {
            if text == limit.to_string() { name.to_string() } else { text }
        };
        return (open(start, i64::MIN, "-Inf"), open(end, i64::MAX, "Inf"));
    };
    let text = |bound: &Value, open: &str| match bound.view() {
        ValueView::Whatever | ValueView::HyperWhatever => open.to_string(),
        _ => bound.to_string_value(),
    };
    (text(start, "-Inf"), text(end, "Inf"))
}

/// Whether a value compares as a number: anything but a string that does not
/// parse as one.
// Cost: O(n) for a string, n = its length; O(1) otherwise.
fn is_numeric_text(v: &Value) -> bool {
    match v.view() {
        ValueView::Str(s) => {
            s.trim().is_empty() || crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_some()
        }
        _ => true,
    }
}

/// Get raw Value endpoints of a GenericRange (for Whatever detection).
pub(in crate::runtime) fn range_raw_endpoints(v: &Value) -> (Value, Value) {
    match v.view() {
        ValueView::GenericRange { start, end, .. } => {
            (start.as_ref().clone(), end.as_ref().clone())
        }
        _ => (Value::NIL, Value::NIL),
    }
}

/// Convert a `GenericRange` endpoint to an exact `BigInt`, when it is one
/// (`Int` or `BigInt`). `None` for anything else — a `Whatever`/`Inf`
/// end, a fractional `Num`/`Rat`, a `Str` endpoint, etc. — so callers fall
/// back to the approximate `f64` computation for those.
fn range_endpoint_as_bigint(v: &Value) -> Option<num_bigint::BigInt> {
    match v.view() {
        ValueView::Int(i) => Some(num_bigint::BigInt::from(i)),
        ValueView::BigInt(n) => Some((**n).clone()),
        ValueView::Enum { .. } => match v.range_endpoint().view() {
            ValueView::Enum { .. } => None,
            _ => range_endpoint_as_bigint(&v.range_endpoint()),
        },
        _ => None,
    }
}
