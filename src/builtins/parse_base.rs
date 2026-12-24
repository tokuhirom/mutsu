//! Implementation of the `parse-base` builtin (sub and method form).
//!
//! Parses a string in the given numeric base (2..36), supporting:
//! - Optional leading sign: `+`, `-`, or U+2212 (MINUS SIGN)
//! - Integer or fractional values (with `.` separator)
//! - ASCII digits/letters and Unicode decimal digits (Nd category)
//!
//! Errors, given as an unhandled `Failure`:
//! - `X::Syntax::Number::RadixOutOfRange` when radix is not in 2..36
//! - `X::Str::Numeric` for malformed input (with `source`, `pos`, `reason`)

use crate::value::{RuntimeError, Value, make_big_rat};
use mutsu_syntax::numeral::read_digits;
use num_bigint::BigInt;
use num_traits::Zero;
use std::collections::HashMap;

fn radix_out_of_range(radix: i64) -> RuntimeError {
    RuntimeError::radix_out_of_range(radix)
}

fn str_numeric_error(source: &str, end: usize, radix: i64) -> RuntimeError {
    let pos = source[..end].chars().count();
    let reason = format!("malformed base-{radix} number");
    let indicator = crate::value::str_numeric::build_source_indicator(source, pos);
    let msg = format!("Cannot convert string to number: {reason} {indicator}");
    let mut attrs = HashMap::new();
    attrs.insert("source".to_string(), Value::str(source.to_string()));
    attrs.insert("pos".to_string(), Value::int(pos as i64));
    attrs.insert("reason".to_string(), Value::str(reason));
    attrs.insert("source-indicator".to_string(), Value::str(indicator));
    attrs.insert("target-name".to_string(), Value::str("Numeric".to_string()));
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let ex = Value::make_instance(crate::sym!("X::Str::Numeric"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Convert a single character to its digit value in the given radix.
/// Returns Some(value) if the character is a valid digit, None otherwise.
/// Shared by `parse-base` and `nqp::radix`: any Unicode Nd digit counts, and
/// the fullwidth Latin letters are digits 10..35 like their ASCII forms.
pub(crate) fn char_digit_value(ch: char, radix: u32) -> Option<u32> {
    mutsu_syntax::numeral::digit_value(ch).filter(|value| *value < radix)
}

/// Parse a string in the given base. The `source` parameter is used for error
/// reporting and should be the original string before any sign stripping.
// Cost: O(d^2), d = digits (a BigInt multiply-add per digit over a growing value).
pub(crate) fn parse_base(s: &str, radix: i64) -> Value {
    read(s, radix).unwrap_or_else(failure)
}

/// The two digits, zero first, of the notation `Int.base` and `Str.parse-base`
/// know by name.
// Cost: O(1).
pub(crate) fn named_binary_digits(name: &str) -> Option<[char; 2]> {
    match name {
        "camel" => Some(['🐪', '🐫']),
        "beer" => Some(['🍺', '🍻']),
        _ => None,
    }
}

/// `$text.parse-base("camel")`: a base-2 number whose digits are `digits`.
// Cost: as [`parse_base`], on `text`.
pub(crate) fn parse_named_binary(text: &str, digits: [char; 2]) -> Value {
    let binary: String = text
        .chars()
        .map(|c| match digits.iter().position(|digit| *digit == c) {
            Some(0) => '0',
            Some(_) => '1',
            None => c,
        })
        .collect();
    parse_base(&binary, 2)
}

/// `$number.base("camel")`: `number` in base 2, spelled with `digits`.
// Cost: O(d), d = binary digits of `number`.
pub(crate) fn render_named_binary(number: &BigInt, digits: [char; 2]) -> String {
    number
        .to_str_radix(2)
        .chars()
        .map(|c| match c {
            '0' => digits[0],
            '1' => digits[1],
            sign => sign,
        })
        .collect()
}

/// The `Failure` of a radix past every machine integer.
// Cost: O(d), d = digits of `radix`.
pub(crate) fn big_radix_out_of_range(radix: &BigInt) -> Value {
    let message = format!("Radix {radix} out of range (allowed: 2..36)");
    let mut attrs = HashMap::new();
    attrs.insert("radix".to_string(), Value::from_bigint(radix.clone()));
    attrs.insert("message".to_string(), Value::str(message.clone()));
    let mut error = RuntimeError::new(message);
    error.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Syntax::Number::RadixOutOfRange"),
        attrs,
    )));
    failure(error)
}

/// The unhandled `Failure` rakudo answers with.
fn failure(error: RuntimeError) -> Value {
    let mut attrs = HashMap::new();
    if let Some(exception) = error.exception {
        attrs.insert("exception".to_string(), *exception);
    }
    attrs.insert("handled".to_string(), Value::FALSE);
    Value::make_instance(crate::sym!("Failure"), attrs)
}

fn read(s: &str, radix: i64) -> Result<Value, RuntimeError> {
    if !(2..=36).contains(&radix) {
        return Err(radix_out_of_range(radix));
    }
    let radix_u = radix as u32;
    let malformed = |end: usize| Err(str_numeric_error(s, end, radix));

    let (negative, start) = match s.chars().next() {
        Some('+') => (false, 1),
        Some(minus @ ('-' | '\u{2212}')) => (true, minus.len_utf8()),
        _ => (false, 0),
    };
    let mut end = start;
    let mut numerator = BigInt::zero();
    let mut denominator = None;
    if !s[start..].starts_with('.') {
        // Without a digit the whole text is at fault, its sign included.
        let Some(whole) = read_digits(s, start, radix_u) else {
            return malformed(0);
        };
        numerator = whole.value;
        end = whole.end;
    }
    if s[end..].starts_with('.') {
        let Some(fraction) = read_digits(s, end + 1, radix_u) else {
            return malformed(end + 1);
        };
        let scale = BigInt::from(radix_u).pow(fraction.count);
        numerator = numerator * &scale + fraction.value;
        denominator = Some(scale);
        end = fraction.end;
    }
    if end != s.len() {
        return malformed(end);
    }
    if negative {
        numerator = -numerator;
    }
    Ok(match denominator {
        Some(denominator) => make_big_rat(numerator, denominator),
        None => Value::from_bigint(numerator),
    })
}
