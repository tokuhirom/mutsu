//! What a numeric `sprintf` directive reads from its argument.

use super::sprintf_validate::{directive_bad_type, numeric_directive_base};
use crate::runtime::{Interpreter, RuntimeError};
use crate::builtins::is_buf_like;
use crate::value::failure_class::is_failure_value;
use crate::value::what_type_name;
use crate::value::{Value, ValueView};

impl Interpreter {
    /// The number the directive `spec` formats for `arg`, or `None` when `arg`
    /// is one already. An integer directive asks an object for `.Int` and a
    /// float one for `.Numeric`; a type object is asked for `.Numeric` by both,
    /// which for a class without its own is 0 with a warning. An object that
    /// answers no number cannot feed the directive (`Directive %d not
    /// applicable for value of type C`): the message names the format `fmt` and
    /// its arguments `args`.
    // Cost: O(1) plus the coercion method called.
    pub(super) fn sprintf_number(
        &mut self,
        arg: &Value,
        spec: char,
        fmt: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        let base = match spec {
            'a' | 'A' => 'a',
            _ => match numeric_directive_base(spec) {
                Some(base) => base,
                None => return Ok(None),
            },
        };
        let wants_int = !matches!(base, 'e' | 'f' | 'g' | 'a');
        let arg = arg.deref_container();
        if is_plain_number(&arg, wants_int) || arg.is_str_value() {
            if base == 'c' && !arg.is_str_value() && code_point(&arg).is_none() {
                return Err(directive_bad_type(base, &what_type_name(&arg), &arg, fmt, args));
            }
            return Ok(None);
        }
        if let ValueView::Package(name) = arg.view() {
            let class = name.resolve();
            // The type object of a numeric enum, of `Bool` or of a subset is
            // refused where the one of a class formats as 0.
            let is_enum = self.is_int_enum_type_name(&class);
            if is_enum {
                self.warn_type_object_numeric_context(&class)?;
            }
            if is_enum
                || matches!(class.as_str(), "Mu" | "Bool" | "UInt")
                || self.types.resolve_subset_base_type(&class) != class
            {
                return Err(directive_bad_type(base, &what_type_name(&arg), &arg, fmt, args));
            }
            if !self.has_user_method(&class, "Numeric") {
                self.warn_type_object_numeric_context(&class)?;
                return Ok(Some(Value::int(0)));
            }
        }
        if arg.is_nil() {
            return self
                .raise_resumable_warning("Use of Nil in numeric context", Value::int(0))
                .map(Some);
        }
        let is_type_object = matches!(arg.view(), ValueView::Package(_));
        let method = if wants_int && !is_type_object {
            "Int"
        } else {
            "Numeric"
        };
        // `Blob.Int` counts the elements, but only `%c` takes a blob for a
        // number.
        let refused = wants_int && base != 'c' && (is_buf_like(&arg) || matches!(arg.view(), ValueView::Uni(..)));
        let number = if refused {
            None
        } else {
            self.sprintf_coerced(&arg, method, wants_int)
                .and_then(|n| self.sprintf_truncated(n, (is_type_object && wants_int) || base == 'c'))
        };
        match number {
            Some(n) if base == 'u' && super::sprintf::star_count(Some(&n)) < 0 => {
                Err(directive_bad_type(base, &what_type_name(&arg), &arg, fmt, args))
            }
            Some(n) if base == 'c' && code_point(&n).is_none() => {
                Err(directive_bad_type(base, &what_type_name(&arg), &arg, fmt, args))
            }
            Some(n) if wants_int && matches!(n.view(), ValueView::Int(_) | ValueView::BigInt(_)) => {
                Ok(Some(n))
            }
            Some(n) if !wants_int && is_plain_number(&n, false) => Ok(Some(n)),
            _ => Err(directive_bad_type(base, &what_type_name(&arg), &arg, fmt, args)),
        }
    }

    /// `arg.method` as a number for an integer (`int`) or a float directive;
    /// `None` when the call dies or answers a `Failure`.
    // Cost: O(1) plus the method called.
    fn sprintf_coerced(&mut self, arg: &Value, method: &str, int: bool) -> Option<Value> {
        let mut number = self
            .call_method_with_values(arg.clone(), method, vec![])
            .ok()?;
        if is_failure_value(&number) {
            number.mark_failure_handled();
            return None;
        }
        // An `Int` or `Num` subclass answers itself, and so does `Real`'s
        // `Numeric` (`Duration`, `Instant`): the directive formats the payload,
        // or the `Bridge`.
        if matches!(number.view(), ValueView::Instance { .. }) {
            number = match super::box_native::scalar_subclass_payload(&number) {
                Some(payload) => payload,
                None => self.call_method_with_values(number, "Bridge", vec![]).ok()?,
            };
        }
        // `5 but R` answers itself too: the directive formats the number the
        // role is mixed into.
        while let ValueView::Mixin(inner, _) = number.view() {
            number = inner.as_ref().clone();
        }
        if !is_plain_number(&number, int) {
            number = self.call_method_with_values(number, "Num", vec![]).ok()?;
        }
        if is_failure_value(&number) {
            number.mark_failure_handled();
            return None;
        }
        Some(number)
    }

    /// `number`, cut to an integer when the directive reads a fraction
    /// (`truncate`).
    // Cost: O(1).
    fn sprintf_truncated(&mut self, number: Value, truncate: bool) -> Option<Value> {
        if !truncate || matches!(number.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            return Some(number);
        }
        let int = self.call_method_with_values(number, "Int", vec![]).ok()?;
        if is_failure_value(&int) {
            int.mark_failure_handled();
            return None;
        }
        Some(int)
    }
}

/// The character `%c` prints for the number `n`.
// Cost: O(1).
pub(super) fn code_point(n: &Value) -> Option<char> {
    let n = n.to_f64().trunc();
    (0.0..=f64::from(u32::from(char::MAX)))
        .contains(&n)
        .then(|| char::from_u32(n as u32))?
}

/// Whether the pure formatter renders `v` under every directive but `%c`: a
/// string, or a number whose integer part it can hold.
// Cost: O(1).
pub(crate) fn formats_natively(v: &Value) -> bool {
    v.is_str_value() || is_plain_number(v, true) && is_plain_number(v, false)
}

/// Whether `v` is a number an integer (`int`) or a float directive formats as
/// it is. A zero denominator is `Inf` or `NaN` to a float directive.
// Cost: O(1).
fn is_plain_number(v: &Value, int: bool) -> bool {
    match v.view() {
        ValueView::Int(_) | ValueView::BigRat(..) => true,
        // A float directive reads the nearest `Num`.
        ValueView::BigInt(_) => int,
        ValueView::Rat(_, d) => d != 0,
        ValueView::FatRat(_, d) => d != 0,
        // A larger `Num` has to become a big integer first.
        ValueView::Num(n) => !int || n.abs() < i64::MAX as f64,
        _ => false,
    }
}
