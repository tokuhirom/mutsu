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
        match value.view() {
            ValueView::Array(items, kind) => {
                // A shaped array's unset cell seed (the Any type object from
                // `Array.new(:shape(...))`) is acceptable like a Nil cell: the
                // typed coercion re-seeds it with the element type object.
                let shaped = kind == crate::value::ArrayKind::Shaped;
                if is_container_constraint {
                    // Each element is checked as a whole against the constraint
                    items.iter().all(|item| {
                        (shaped && item.is_any_type_object())
                            || self.declared_type_matches(constraint, item)
                    })
                } else {
                    // Recurse into sub-arrays for simple element types
                    items.iter().all(|item| {
                        (shaped && item.is_any_type_object())
                            || self.array_elements_match_constraint(constraint, item)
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
                    // Recurse into sub-arrays for simple element types
                    items
                        .iter()
                        .all(|item| self.array_elements_match_constraint(constraint, item))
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

    /// Build the appropriate error for a typed-array initializer whose elements
    /// fail the element type constraint. Native integer arrays produce an AdHoc
    /// "Cannot unbox" error; boxed types produce X::TypeCheck::Assignment naming
    /// the offending element.
    pub(super) fn typed_array_element_error(
        &mut self,
        var_name: Option<&str>,
        base_constraint: &str,
        constraint: &str,
        value: &Value,
    ) -> RuntimeError {
        let bad = self
            .first_array_element_mismatch(constraint, value)
            .unwrap_or_else(|| value.clone());
        if crate::runtime::native_types::is_native_array_element_type(base_constraint) {
            return RuntimeError::new(format!(
                "Cannot unbox a {} to {}.",
                crate::runtime::value_type_name(&bad),
                base_constraint,
            ));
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
        match value.view() {
            ValueView::Array(items, ..) => {
                for item in items.iter() {
                    if is_container_constraint {
                        if !self.declared_type_matches(constraint, item) {
                            return Some(item.clone());
                        }
                    } else if let Some(bad) = self.first_array_element_mismatch(constraint, item) {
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
                    } else if let Some(bad) = self.first_array_element_mismatch(constraint, item) {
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

    fn range_endpoints(&self, left: Value, right: Value) -> Result<(Value, Value), RuntimeError> {
        // Rakudo throws a `Failure` at the end of a number's range here, and any
        // other one when the range is first read.
        Self::unhandled_failure_error(&left)?;
        Self::unhandled_failure_error(&right)?;
        let open = |v: &Value| matches!(v.view(), ValueView::Whatever | ValueView::HyperWhatever);
        // `*..4` is the value `-Inf..4` is, and `*..*` is `-Inf..Inf`.
        // The endpoints are checked with the star, which leaves a string end a
        // string: `*.."5"` runs up to "5", where `-Inf.."5"` runs up to 5.
        let from_star = open(&left);
        let right = if from_star && open(&right) {
            Value::num(f64::INFINITY)
        } else {
            right
        };
        let (left, right) =
            checked_range_endpoints(left, right, |im| self.complex_im_is_negligible(im))?;
        let left = if from_star {
            Value::num(f64::NEG_INFINITY)
        } else {
            left
        };
        Ok((left, right))
    }

    /// Build a Range value from an operator name (`..`, `..^`, `^..`, `^..^`)
    /// and already-evaluated endpoints. Shared by the dedicated range opcodes
    /// (which pop `left`/`right` off the stack) and metaop bases like `Z..` /
    /// `X..^`, which hand endpoints in directly.
    pub(crate) fn build_range_value_for_op(
        &self,
        op: &str,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        match op {
            ".." => self.build_range_value(left, right),
            "..^" => self.build_range_excl_value(left, right),
            "^.." => self.build_range_excl_start_value(left, right),
            "^..^" => self.build_range_excl_both_value(left, right),
            _ => unreachable!("build_range_value_for_op called with non-range op: {op}"),
        }
    }

    fn build_range_value(&self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        let written = written_ends(&left, &right);
        let (left, right) = self.range_endpoints(left, right)?;
        let result = match (left.view(), right.view()) {
            (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, false, false),
            (ValueView::Int(a), ValueView::Num(b)) if b.is_infinite() && b.is_sign_positive() => {
                Value::range(a, i64::MAX)
            }
            (ValueView::Int(a), ValueView::Whatever) => Value::range(a, i64::MAX),
            (ValueView::Int(a), ValueView::HyperWhatever) => Value::range(a, i64::MAX),
            // A `-Inf` start is NOT collapsed to the i64::MIN sentinel: such a
            // range iterates its `-Inf` start ad infinitum (`-Inf+1 == -Inf`),
            // so it must stay a GenericRange preserving the `Num` endpoint. The
            // i64 sentinel would instead count up from i64::MIN, yielding bogus
            // integers (`(-Inf..0).map` would give i64::MIN+n, not -Inf).
            (ValueView::Num(a), ValueView::Int(_)) if a.is_infinite() && a.is_sign_negative() => {
                Value::generic_range(left.clone(), right.clone(), false, false)
            }
            (ValueView::Str(a), ValueView::Whatever) => Value::generic_range(
                Value::str_arc(a.clone()),
                Value::HYPER_WHATEVER,
                false,
                false,
            ),
            (ValueView::Str(a), ValueView::HyperWhatever) => Value::generic_range(
                Value::str_arc(a.clone()),
                Value::HYPER_WHATEVER,
                false,
                false,
            ),
            (ValueView::Str(a), ValueView::Str(b)) => Value::generic_range(
                Value::str_arc(a.clone()),
                Value::str_arc(b.clone()),
                false,
                false,
            ),
            (_, _) if left.is_numeric() && right.is_numeric() => {
                Value::generic_range(left.clone(), right.clone(), false, false)
            }
            (ValueView::Str(a), _) if right.is_numeric() => {
                Value::generic_range(Value::str_arc(a.clone()), right.clone(), false, false)
            }
            // WhateverCode endpoint: e.g. 0..*-2
            (_, ValueView::Sub(_)) | (ValueView::Sub(_), _) => {
                Value::generic_range(left.clone(), right.clone(), false, false)
            }
            _ => Value::generic_range(left.clone(), right.clone(), false, false),
        };
        Ok(with_written_ends(result, written))
    }

    fn build_range_excl_value(&self, left: Value, right: Value) -> Result<Value, RuntimeError> {
        let written = written_ends(&left, &right);
        let (left, right) = self.range_endpoints(left, right)?;
        let result = match (left.view(), right.view()) {
            (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, false, true),
            (_, _) if left.is_numeric() || right.is_numeric() => {
                Value::generic_range(left.clone(), right.clone(), false, true)
            }
            _ => Value::generic_range(left.clone(), right.clone(), false, true),
        };
        Ok(with_written_ends(result, written))
    }

    fn build_range_excl_start_value(
        &self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let written = written_ends(&left, &right);
        let (left, right) = self.range_endpoints(left, right)?;
        let result = match (left.view(), right.view()) {
            (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, true, false),
            (_, _) if left.is_numeric() || right.is_numeric() => {
                Value::generic_range(left.clone(), right.clone(), true, false)
            }
            _ => Value::generic_range(left.clone(), right.clone(), true, false),
        };
        Ok(with_written_ends(result, written))
    }

    fn build_range_excl_both_value(
        &self,
        left: Value,
        right: Value,
    ) -> Result<Value, RuntimeError> {
        let written = written_ends(&left, &right);
        let (left, right) = self.range_endpoints(left, right)?;
        let result = match (left.view(), right.view()) {
            (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, true, true),
            (_, _) if left.is_numeric() || right.is_numeric() => {
                Value::generic_range(left.clone(), right.clone(), true, true)
            }
            _ => Value::generic_range(left.clone(), right.clone(), true, true),
        };
        Ok(with_written_ends(result, written))
    }

    // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
    pub(super) fn exec_make_range_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<..>", Self::exec_make_range_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        let (left, right) = (
            self.numify_container_endpoint(left)?,
            self.numify_container_endpoint(right)?,
        );
        let result = self.build_range_value(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
    pub(super) fn exec_make_range_excl_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<..^>", Self::exec_make_range_excl_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        let (left, right) = (
            self.numify_container_endpoint(left)?,
            self.numify_container_endpoint(right)?,
        );
        let result = self.build_range_excl_value(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
    pub(super) fn exec_make_range_excl_start_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<^..>", Self::exec_make_range_excl_start_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        let (left, right) = (
            self.numify_container_endpoint(left)?,
            self.numify_container_endpoint(right)?,
        );
        let result = self.build_range_excl_start_value(left, right)?;
        self.stack.push(result);
        Ok(())
    }

    // Cost: O(s + d), s = string endpoint length; d = caller depth for Complex coercion.
    pub(super) fn exec_make_range_excl_both_op(&mut self) -> Result<(), RuntimeError> {
        if self.thread_infix("infix:<^..^>", Self::exec_make_range_excl_both_op)? {
            return Ok(());
        }
        let right = self.stack.pop().unwrap();
        let left = self.stack.pop().unwrap();
        let right = self.fetch_proxy_operand(right)?;
        let left = self.fetch_proxy_operand(left)?;
        let (left, right) = (
            self.numify_container_endpoint(left)?,
            self.numify_container_endpoint(right)?,
        );
        let result = self.build_range_excl_both_value(left, right)?;
        self.stack.push(result);
        Ok(())
    }
}

/// The allomorphs among the ends a range is built from; `None` when there is
/// none, which is told from the tags.
// Cost: O(1).
fn written_ends(left: &Value, right: &Value) -> Option<(Option<Value>, Option<Value>)> {
    let ends = (left.as_mixed_in_number(), right.as_mixed_in_number());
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
    let range = match (left.view(), right.view()) {
        (ValueView::Int(a), ValueView::Int(b)) => int_range(a, b, excludes_min, excludes_max),
        (ValueView::Int(a), ValueView::Num(b))
            if b == f64::INFINITY && !excludes_min && !excludes_max =>
        {
            Value::range(a, i64::MAX)
        }
        _ => Value::generic_range(left, right, excludes_min, excludes_max),
    };
    Ok(with_written_ends(range, written))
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
        ValueView::Array(..)
        | ValueView::Slip(..)
        | ValueView::LazyList(..)
        | ValueView::Hash(..)
        | ValueView::Set(..)
        | ValueView::Bag(..)
        | ValueView::Mix(..) => true,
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
