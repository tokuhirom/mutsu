//! The two ends of `..`, `..^`, `^..` and `^..^`, as rakudo's `Range.new`
//! takes them. The start decides:
//!
//! - A `Real` start: a `Cool` end is its number (`5 .. "7"`, `5 .. @a`,
//!   `5 .. Nil`), and an end of any other type stays (`5 .. Buf.new(1)`).
//! - A list start is its number of elements, and so is a list end.
//! - Any other start leaves both ends as they are (`%h .. @a`).

use super::vm_misc_typed_range::{
    check_range_invalid_arg, parse_range_string_endpoint, settled_range,
};
use super::*;

/// What a start asks of the end.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Start {
    Real,
    /// A type object of a `Real` type (`Int .. 5`).
    UndefinedReal,
    List,
    Other,
}

/// The type a type object names, when it is a `Real` one.
// Cost: O(1).
fn undefined_real(value: &Value) -> Option<Symbol> {
    match value.view() {
        ValueView::Package(name)
            if crate::runtime::undefined_numeric::is_real_type_name(name.as_str()) =>
        {
            Some(name)
        }
        _ => None,
    }
}

/// Whether `name` is a type of the program: a class, an enum or a subset.
// Cost: O(1).
fn is_program_type(name: Symbol) -> bool {
    let name = name.as_str();
    crate::builtin_types::catalog::builtin_type_info(name).is_none() && !name.contains('[')
}

/// Whether `value` is a `List`, an `Array` or a `Slip`.
// Cost: O(1).
fn is_list(value: &Value) -> bool {
    match value.view() {
        ValueView::Array(..) | ValueView::Slip(..) | ValueView::LazyList(..) => true,
        ValueView::Seq(body) => matches!(
            body.view(),
            crate::value::SeqView::List | crate::value::SeqView::ItemList
        ),
        _ => false,
    }
}

impl Interpreter {
    /// The Range `left .. right`, without its first or last value where the
    /// operator excludes one.
    // Cost: O(1) for two integers; else O(s), s = length of a string end, plus
    // the `.Numeric` call of an object.
    pub(crate) fn range_between(
        &mut self,
        left: Value,
        right: Value,
        excludes_min: bool,
        excludes_max: bool,
    ) -> Result<Value, RuntimeError> {
        if let (Some(a), Some(b)) = (left.as_int(), right.as_int()) {
            return Ok(crate::builtins::arith::range::int_range(
                a,
                b,
                excludes_min,
                excludes_max,
            ));
        }
        let left = self.fetch_proxy_operand(left)?;
        let right = self.fetch_proxy_operand(right)?;
        for end in [&left, &right] {
            if let Some(err) = self.failure_to_runtime_error_if_unhandled(end) {
                return Err(err);
            }
        }
        let op = match (excludes_min, excludes_max) {
            (false, false) => "..",
            (false, true) => "..^",
            (true, false) => "^..",
            (true, true) => "^..^",
        };
        self.refuse_outside_any(op, &left, &right)?;
        let open = |v: &Value| matches!(v.view(), ValueView::Whatever | ValueView::HyperWhatever);
        // `*..4` is the value `-Inf..4` is, and `*..*` is `-Inf..Inf`. A star
        // leaves the end as it is: `*.."5"` runs up to "5", where `-Inf.."5"`
        // runs up to 5.
        if open(&left) {
            let right = if open(&right) {
                Value::num(f64::INFINITY)
            } else {
                bare_end(right)
            };
            if let Some(err) = check_range_invalid_arg(&left, &right) {
                return Err(err);
            }
            let left = Value::num(f64::NEG_INFINITY);
            return Ok(settled_range(left, right, excludes_min, excludes_max));
        }
        let right = last_end(&left, right);
        // `@a .. *` is no Range of numbers: the star leaves the start alone.
        let (left, start) = if open(&right) && is_list(left.descalarize()) {
            (bare_end(left), Start::Other)
        } else {
            self.range_start(bare_end(left))?
        };
        let right = self.range_end(right, start)?;
        if let Some(err) = check_range_invalid_arg(&left, &right) {
            return Err(err);
        }
        if start == Start::UndefinedReal
            && let Some(name) = self.undefined_real_type(&left)
            && (right.is_numeric()
                || matches!(right.view(), ValueView::Bool(_))
                || self.is_real_object(&right)
                || self.is_bridged_type(&right))
            && !open(&right)
        {
            return Err(RuntimeError::numeric_uninitialized(name.as_str()));
        }
        Ok(settled_range(left, right, excludes_min, excludes_max))
    }

    /// [`undefined_real`], and a type of the program that is a `Real` one: an
    /// enum, a class that inherits from `Int`, or a subset of either. A type with
    /// a `Bridge` of its own answers a number and is an end like any other.
    // Cost: O(1); O(d) for a type of the program, d = its MRO depth.
    fn undefined_real_type(&mut self, value: &Value) -> Option<Symbol> {
        undefined_real(value).or_else(|| match value.view() {
            ValueView::Package(name) if is_program_type(name) => {
                let refused = self.type_matches_value("Real", value) && {
                    let class = self.types.resolve_subset_base_type(name.as_str());
                    !self.has_user_method(&class, "Bridge")
                };
                refused.then_some(name)
            }
            _ => None,
        })
    }

    /// Whether `value` is the type object of a class of the program that is a
    /// `Real` number by a `Bridge` of its own.
    // Cost: O(1); O(d) for a type of the program, d = its MRO depth.
    fn is_bridged_type(&mut self, value: &Value) -> bool {
        matches!(value.view(), ValueView::Package(name) if is_program_type(name))
            && self.type_matches_value("Real", value)
            && self.undefined_real_type(value).is_none()
    }

    /// The start of a Range, and what it asks of the end.
    // Cost: O(1), plus the count of a list.
    fn range_start(&mut self, left: Value) -> Result<(Value, Start), RuntimeError> {
        if left.is_match_instance() {
            let number = crate::runtime::coerce_to_numeric(Value::str(left.to_string_value()));
            return Ok((number, Start::Real));
        }
        if self.undefined_real_type(&left).is_some() {
            return Ok((left, Start::UndefinedReal));
        }
        if self.is_list_end(&left) {
            return Ok((self.end_as_number(left)?, Start::List));
        }
        let is_real = left.is_numeric()
            || left.as_mixed_in_number().is_some()
            || crate::value::numeric_payload::numeric_subclass_payload(&left).is_some()
            || matches!(
                left.view(),
                ValueView::Bool(_) | ValueView::Enum { .. } | ValueView::Mixin(..)
                    if crate::runtime::coerce_to_numeric(left.clone()).is_numeric()
            )
            || matches!(left.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("Duration") || class_name == crate::sym!("Instant"))
            || self.is_real_object(&left)
            || self.is_bridged_type(&left);
        Ok((left, if is_real { Start::Real } else { Start::Other }))
    }

    /// The end of a Range whose start is a `start`.
    // Cost: O(s), s = length of a string, plus the count of a list or the
    // `.Numeric` call of an object.
    fn range_end(&mut self, right: Value, start: Start) -> Result<Value, RuntimeError> {
        match start {
            Start::Other => return Ok(right),
            Start::List if self.is_list_end(&right) => return self.end_as_number(right),
            Start::List => return Ok(right),
            Start::Real | Start::UndefinedReal => {}
        }
        if right.is_match_instance() {
            return Ok(crate::runtime::coerce_to_numeric(Value::str(
                right.to_string_value(),
            )));
        }
        match right.view() {
            ValueView::Str(text) => {
                let number = parse_range_string_endpoint(&text)?;
                if let ValueView::Complex(re, im) = number.view() {
                    if !self.complex_im_is_negligible(im) {
                        return Err(crate::builtins::methods_0arg::complex_not_real_error(
                            re, im, "Real", &number,
                        ));
                    }
                    return Ok(Value::num(re));
                }
                Ok(number)
            }
            ValueView::Nil => self.numify_undefined_operand(right, "Numeric", None),
            ValueView::Package(name) => {
                if self.undefined_real_type(&right).is_some() {
                    return Err(RuntimeError::numeric_uninitialized(name.as_str()));
                }
                if name != crate::sym!("Complex") && self.type_matches_value("Cool", &right) {
                    return self.numify_undefined_operand(right, "Numeric", None);
                }
                Ok(right)
            }
            _ if self.is_list_end(&right)
                || matches!(right.view(), ValueView::Hash(_))
                || matches!(
                    right.view(),
                    ValueView::Instance { .. } | ValueView::Mixin(..)
                ) && right.as_mixed_in_number().is_none()
                    && (crate::runtime::undefined_numeric::is_io_path(&right)
                        || self.type_matches_value("Map", &right)) =>
            {
                self.end_as_number(right)
            }
            _ => Ok(right),
        }
    }

    /// [`is_list`], and an object of a class that is a `List`
    /// (`class A is Array`, `[1, 2] but R`).
    // Cost: O(1); O(d) for an object, d = its MRO depth.
    fn is_list_end(&mut self, value: &Value) -> bool {
        match value.view() {
            ValueView::Instance { .. } => {
                !value.is_match_instance() && self.type_matches_value("List", value)
            }
            ValueView::Mixin(inner, mixins) => {
                crate::value::types::allomorph_type_name(inner, mixins).is_none()
                    && self.type_matches_value("List", value)
            }
            _ => is_list(value),
        }
    }

    // Cost: that of `prefix:<+>`.
    fn end_as_number(&mut self, value: Value) -> Result<Value, RuntimeError> {
        self.stack.push(value);
        self.exec_num_coerce_op()?;
        let number = self.stack.pop().unwrap_or(Value::NIL);
        match self.failure_to_runtime_error_if_unhandled(&number) {
            Some(err) => Err(err),
            None => Ok(number),
        }
    }
}

/// [`bare_end`] for the last value of a Range that starts at `first`. From one
/// character to another, a string mixed into the last one stays: the Range
/// runs up to that, though it compares with its own character
/// (`"a" .. ("c" but "b")`).
// Cost: O(1).
fn last_end(first: &Value, value: Value) -> Value {
    let held = value.deref_container().descalarize().clone();
    if let ValueView::Mixin(inner, mixins) = held.view()
        && mixins.get("Str").is_some()
        && is_one_character(inner)
        && is_one_character(first.deref_container().descalarize())
    {
        return held;
    }
    bare_end(value)
}

/// Whether `value` is a string of one character.
// Cost: O(1).
fn is_one_character(value: &Value) -> bool {
    matches!(value.view(), ValueView::Str(text)
        if text.chars().next().is_some_and(|first| first.len_utf8() == text.len()))
}

/// `value` out of its containers; a string without the roles mixed into it.
// Cost: O(1).
fn bare_end(value: Value) -> Value {
    match value.view() {
        ValueView::Scalar(inner) => bare_end(inner.clone()),
        ValueView::ContainerRef(_) => bare_end(value.deref_container()),
        ValueView::Mixin(inner, _) if matches!(inner.view(), ValueView::Str(_)) => {
            inner.as_ref().clone()
        }
        _ => value,
    }
}
