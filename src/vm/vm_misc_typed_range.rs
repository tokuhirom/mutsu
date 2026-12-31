use super::*;
use crate::builtins::arith::range::int_range;

impl Interpreter {
    pub(super) fn array_elements_match_constraint(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> bool {
        // Container element constraints like `Array` or `Array[Int]` match each
        // element as a whole. Scalar constraints like `Int` recurse into nested arrays.
        let constraint_base = constraint
            .split_once('[')
            .map_or(constraint, |(base, _)| base);
        let is_container_constraint = matches!(
            constraint_base,
            "Array" | "Hash" | "List" | "Seq" | "Positional" | "Associative"
        );
        // Another thread may change the array while its elements are checked.
        let snapshot = crate::value::container_read::shared_snapshot(value);
        let value = snapshot.as_ref().unwrap_or(value);
        match value.view() {
            ValueView::Array(items, kind) => {
                // A shaped array's unset cell seed (the Any type object from
                // `Array.new(:shape(...))`) is acceptable like a Nil cell: the
                // typed coercion re-seeds it with the element type object.
                let shaped = kind.is_shaped();
                // The rows of `my Hash @a[2, 1]` are no elements.
                if is_container_constraint
                    && shaped
                    && crate::value::shaped_array::shaped_array_has_rows(value)
                {
                    return crate::value::shaped_array::shaped_array_leaves(value)
                        .iter()
                        .all(|item| {
                            item.is_any_type_object()
                                || self.declared_type_matches(constraint, item)
                        });
                }
                if is_container_constraint {
                    // Each element is checked as a whole against the constraint
                    items.iter().all(|item| {
                        (shaped && item.is_any_type_object())
                            || self.declared_type_matches(constraint, item)
                    })
                } else {
                    items.iter().all(|item| {
                        (shaped && item.is_any_type_object())
                            || self.element_matches_constraint(constraint, item)
                    })
                }
            }
            ValueView::Seq(items) => {
                if is_container_constraint {
                    // Each element is checked as a whole against the constraint
                    items
                        .iter()
                        .all(|item| self.declared_type_matches(constraint, item))
                } else {
                    items
                        .iter()
                        .all(|item| self.element_matches_constraint(constraint, item))
                }
            }
            ValueView::Nil => true,
            // A type-object hole (e.g. an `Any` gap) is acceptable for a native
            // array: it is coerced to the array's default on store.
            ValueView::Package(_)
                if crate::runtime::native_types::is_native_array_element_type(constraint) =>
            {
                true
            }
            _ => self.declared_type_matches(constraint, value),
        }
    }

    /// Whether one element fits: a list that is itself of the element type
    /// (`subset Row of Array`, `Iterable`), else a row of a shaped array, whose
    /// own elements are checked.
    // Cost: one type match, and as `array_elements_match_constraint` for a row.
    fn element_matches_constraint(&mut self, constraint: &str, item: &Value) -> bool {
        (matches!(item.view(), ValueView::Array(..) | ValueView::Seq(_))
            && self.declared_type_matches(constraint, item))
            || self.array_elements_match_constraint(constraint, item)
    }

    /// `value`, the initializer of an array of the native type `constraint`,
    /// with the native value that each object among its elements boxes.
    /// `None` when it has no such element.
    // Cost: O(|constraint|) when the type is not native; else O(n), n =
    // elements, plus that of `TypeState::native_value_in_object` per object.
    pub(super) fn native_elements_unboxed(
        &mut self,
        constraint: &str,
        value: &Value,
    ) -> Option<Value> {
        let (base, _) = crate::runtime::types::strip_type_smiley(constraint);
        if !crate::runtime::native_types::is_native_array_element_type(base) {
            return None;
        }
        // A `Seq` is pushed value by value, and a push takes no object.
        let ValueView::Array(data, kind) = value.view() else {
            return None;
        };
        let is_object = |item: &Value| {
            matches!(
                item.view(),
                ValueView::Instance { .. } | ValueView::ContainerRef(_)
            )
        };
        if !data.iter().any(is_object) {
            return None;
        }
        let mut items: Vec<Value> = data.iter().cloned().collect();
        let mut changed = false;
        for item in &mut items {
            let held = self
                .types
                .native_value_in_object(base, &item.deref_container());
            if let Some(held) = held {
                *item = held;
                changed = true;
            }
        }
        if !changed {
            return None;
        }
        Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items)),
            kind,
        ))
    }

    /// Build the appropriate error for a typed-array initializer whose elements
    /// fail the element type constraint. Native arrays produce an AdHoc
    /// "cannot unbox" error; boxed types produce X::TypeCheck::Assignment naming
    /// the offending element.
    pub(super) fn typed_array_element_error(
        &mut self,
        var_name: Option<&str>,
        base_constraint: &str,
        constraint: &str,
        value: &Value,
    ) -> RuntimeError {
        let snapshot = crate::value::container_read::shared_snapshot(value);
        let value = snapshot.as_ref().unwrap_or(value);
        let bad = self
            .first_array_element_mismatch(constraint, value)
            .unwrap_or_else(|| value.clone());
        if crate::runtime::native_types::is_native_array_element_type(base_constraint) {
            return crate::runtime::nqp_ops_coerce::cannot_unbox_to(base_constraint, &bad);
        }
        let name = var_name.unwrap_or("@");
        self.type_check_element_failure(name, constraint, &bad)
    }

    /// Like `array_elements_match_constraint`, but returns the first element that
    /// does not satisfy the constraint (recursing into sub-arrays for scalar
    /// element types), used to build a precise type-check error.
    fn first_array_element_mismatch(&mut self, constraint: &str, value: &Value) -> Option<Value> {
        let constraint_base = constraint
            .split_once('[')
            .map_or(constraint, |(base, _)| base);
        let is_container_constraint = matches!(
            constraint_base,
            "Array" | "Hash" | "List" | "Seq" | "Positional" | "Associative"
        );
        // The array may be an element of the one that is assigned, so each level
        // takes its own copy: another thread may change it.
        let snapshot = crate::value::container_read::shared_snapshot(value);
        let value = snapshot.as_ref().unwrap_or(value);
        match value.view() {
            ValueView::Array(items, ..) => {
                for item in items.iter() {
                    if is_container_constraint {
                        if !self.declared_type_matches(constraint, item) {
                            return Some(item.clone());
                        }
                    } else if !self.element_matches_constraint(constraint, item)
                        && let Some(bad) = self.first_array_element_mismatch(constraint, item)
                    {
                        return Some(bad);
                    }
                }
                None
            }
            ValueView::Seq(items) => {
                for item in items.iter() {
                    if is_container_constraint {
                        if !self.declared_type_matches(constraint, item) {
                            return Some(item.clone());
                        }
                    } else if !self.element_matches_constraint(constraint, item)
                        && let Some(bad) = self.first_array_element_mismatch(constraint, item)
                    {
                        return Some(bad);
                    }
                }
                None
            }
            ValueView::Nil => None,
            _ => {
                if self.declared_type_matches(constraint, value) {
                    None
                } else {
                    Some(value.clone())
                }
            }
        }
    }

    /// The Range an operator name (`..`, `..^`, `^..`, `^..^`) builds from two
    /// evaluated ends: the metaop bases `Z..`, `X..^`.
    // Cost: that of `range_between`.
    pub(crate) fn build_range_value_for_op(
        &mut self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        self.range_between(left, right, op.starts_with('^'), op.ends_with('^'))
    }

    // Cost: that of `range_between`.
    fn exec_range_op(
        &mut self,
        excludes_min: bool,
        excludes_max: bool,
    ) -> Result<(), RuntimeError> {
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let range = self.range_between(left, right, excludes_min, excludes_max)?;
        self.stack.push(range);
        Ok(())
    }

    // Cost: that of `range_between`, for each eigenstate of a Junction.
    pub(crate) fn exec_make_range_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<..>", Self::exec_make_range_op)? {
            return Ok(());
        }
        self.exec_range_op(false, false)
    }

    // Cost: as `exec_make_range_op`.
    pub(super) fn exec_make_range_excl_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<..^>", Self::exec_make_range_excl_op)? {
            return Ok(());
        }
        self.exec_range_op(false, true)
    }

    // Cost: as `exec_make_range_op`.
    pub(super) fn exec_make_range_excl_start_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<^..>", Self::exec_make_range_excl_start_op)? {
            return Ok(());
        }
        self.exec_range_op(true, false)
    }

    // Cost: as `exec_make_range_op`.
    pub(super) fn exec_make_range_excl_both_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<^..^>", Self::exec_make_range_excl_both_op)? {
            return Ok(());
        }
        self.exec_range_op(true, true)
    }
}

/// The number or the string an object of a class that is one holds.
// Cost: O(1).
pub(super) fn held_end(end: &Value) -> Option<Value> {
    end.plain_instance_class()?;
    crate::value::numeric_payload::native_base_payload(end).filter(|held| {
        held.is_str_value()
            || crate::value::types::is_built_in_number(held)
                && !matches!(held.view(), ValueView::Complex(..))
    })
}

/// The allomorphs among the ends a range is built from; `None` when there is
/// none, which is told from the tags.
// Cost: O(1).
fn written_ends(left: &Value, right: &Value) -> Option<(Option<Value>, Option<Value>)> {
    let written = |end: &Value| {
        end.as_mixed_in_number()
            .or_else(|| held_end(end).map(|_| end.clone()))
    };
    let ends = (written(left), written(right));
    (ends.0.is_some() || ends.1.is_some()).then_some(ends)
}

/// `range` with the allomorphs `written` as the ends it shows (`.min`,
/// `.raku`); it goes on computing with their numbers.
// Cost: O(1).
fn with_written_ends(range: Value, written: Option<(Option<Value>, Option<Value>)>) -> Value {
    let Some((left, right)) = written else {
        return range;
    };
    let Some((start, end, excl_start, excl_end)) =
        crate::builtins::arith::range::range_bounds(&range)
    else {
        return range;
    };
    // An open end of a compact range is its largest integer.
    let end = if matches!(range.view(), ValueView::Range(_, i64::MAX)) {
        Value::num(f64::INFINITY)
    } else {
        end
    };
    let ends = (
        left.unwrap_or_else(|| start.clone()),
        right.unwrap_or_else(|| end.clone()),
    );
    Value::range_with_written_ends((start, end), (excl_start, excl_end), ends)
}

/// The endpoints as a Range holds them: containers and lists as their
/// numbers, a Str end after a numeric start as the number it spells.
/// `negligible` tells which imaginary parts count as zero.
// Cost: O(s), s = string endpoint length.
fn checked_range_endpoints(
    left: Value,
    right: Value,
    negligible: impl Fn(f64) -> bool,
) -> Result<(Value, Value), RuntimeError> {
    let left = scalarize_range_endpoint(left);
    let mut right = scalarize_range_endpoint(right);
    if (left.is_numeric() && !matches!(left.view(), ValueView::Whatever)
        || matches!(left.view(), ValueView::Bool(_)))
        && let ValueView::Str(text) = right.view()
    {
        let parsed = parse_range_string_endpoint(&text)?;
        right = if let ValueView::Complex(re, im) = parsed.view() {
            if !negligible(im) {
                return Err(crate::builtins::methods_0arg::complex_not_real_error(
                    re, im, "Real", &parsed,
                ));
            }
            Value::num(re)
        } else {
            parsed
        };
    }
    if let Some(err) = check_range_invalid_arg(&left, &right) {
        return Err(err);
    }
    Ok((left, right))
}

/// `Range.new(left, right, :excludes-min, :excludes-max)` for a built-in that
/// computed its endpoints (`minmax`).
// Cost: O(s), s = string endpoint length.
pub(crate) fn range_of_endpoints(
    left: Value,
    right: Value,
    excludes_min: bool,
    excludes_max: bool,
) -> Result<Value, RuntimeError> {
    let written = written_ends(&left, &right);
    let (left, right) = checked_range_endpoints(left, right, |im| im == 0.0)?;
    Ok(with_written_ends(
        plain_range(left, right, excludes_min, excludes_max),
        written,
    ))
}

/// The Range of two ends that are settled (`vm_range_ends`), an allomorph
/// among them being the end it shows.
// Cost: O(1).
pub(super) fn settled_range(
    left: Value,
    right: Value,
    excludes_min: bool,
    excludes_max: bool,
) -> Value {
    let written = written_ends(&left, &right);
    let number = |end: Value| match end.view() {
        ValueView::Mixin(inner, _) if crate::value::types::is_built_in_number(inner) => {
            runtime::coerce_to_numeric(end)
        }
        _ => held_end(&end).unwrap_or(end),
    };
    with_written_ends(
        plain_range(number(left), number(right), excludes_min, excludes_max),
        written,
    )
}

/// The Range value of two ends, as compact as they allow.
// Cost: O(1).
fn plain_range(left: Value, right: Value, excludes_min: bool, excludes_max: bool) -> Value {
    let inclusive = !excludes_min && !excludes_max;
    match (left.view(), right.view()) {
        (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, excludes_min, excludes_max),
        (ValueView::Int(a), ValueView::Num(b)) if b == f64::INFINITY && inclusive => {
            Value::range(a, i64::MAX)
        }
        (ValueView::Int(a), ValueView::Whatever | ValueView::HyperWhatever) if inclusive => {
            Value::range(a, i64::MAX)
        }
        (ValueView::Str(_), ValueView::Whatever) if inclusive => {
            Value::generic_range(left, Value::HYPER_WHATEVER, false, false)
        }
        _ => Value::generic_range(left, right, excludes_min, excludes_max),
    }
}

/// Check if a range endpoint is invalid (Range, Complex, Seq, etc.) and return
/// X::Range::InvalidArg if so.
pub(crate) fn check_range_invalid_arg(left: &Value, right: &Value) -> Option<RuntimeError> {
    fn is_invalid_endpoint(v: &Value) -> bool {
        matches!(
            v.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Complex(..)
                | ValueView::Seq(_)
        )
    }
    fn invalid_value(v: &Value) -> Option<&Value> {
        if is_invalid_endpoint(v) {
            Some(v)
        } else {
            None
        }
    }
    let got = invalid_value(left).or_else(|| invalid_value(right));
    got.map(|v| {
        let type_name = crate::runtime::value_type_name(v);
        let mut ex_attrs = std::collections::HashMap::new();
        ex_attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "{} objects are not valid endpoints for Ranges",
                type_name
            )),
        );
        // For Seq endpoints, store the type object (Raku behavior); for others,
        // store the actual value.
        let got_val = if matches!(v.view(), ValueView::Seq(_)) {
            Value::package(Symbol::intern(type_name))
        } else {
            v.clone()
        };
        ex_attrs.insert("got".to_string(), got_val);
        let exception = Value::make_instance(crate::sym!("X::Range::InvalidArg"), ex_attrs);
        RuntimeError::from_exception_value(exception)
    })
}

pub(super) fn scalarize_range_endpoint(value: Value) -> Value {
    let coerce = match value.view() {
        ValueView::Scalar(inner) => {
            return scalarize_range_endpoint(inner.clone());
        }
        // A container an `is rw` accessor handed back (`W[1]` of a tied
        // array): the endpoint is what it holds.
        ValueView::ContainerRef(_) => {
            return scalarize_range_endpoint(value.deref_container());
        }
        ValueView::Instance { .. } if value.is_match_instance() => {
            return runtime::coerce_to_numeric(Value::str(value.to_string_value()));
        }
        // An object that is a number or a string (`class V is Int`) counts as
        // the one it holds (#24805).
        ValueView::Instance { .. } if let Some(held) = held_end(&value) => {
            return held;
        }
        ValueView::Array(..)
        | ValueView::Slip(..)
        | ValueView::LazyList(..)
        | ValueView::Hash(..) => true,
        // A Set, Bag or Mix stays the endpoint it is.
        // An allomorph (IntStr/RatStr/NumStr/…) as a Range endpoint coerces
        // to its numeric value, so `0..<5>` is `0..5` (not a degenerate
        // single-element range over the un-numified Mixin).
        // A number with a role (`1 but R`) counts the same way.
        ValueView::Mixin(inner, _) => crate::value::types::is_built_in_number(inner),
        // Seq is NOT scalarized here — it must be caught by check_range_invalid_arg
        ValueView::Seq(..) => false,
        _ => false,
    };
    if coerce {
        runtime::coerce_to_numeric(value)
    } else {
        value
    }
}

pub(super) fn parse_range_string_endpoint(text: &str) -> Result<Value, RuntimeError> {
    if let Some(value) = crate::value::str_numeric::parse_raku_str_to_numeric(text) {
        return Ok(value);
    }
    let (pos, reason) = crate::value::str_numeric::str_numeric_failure(text)
        .expect("a string that failed numeric parsing has a failure reason");
    Err(runtime::utils::str_numeric_error(text, pos, &reason))
}
