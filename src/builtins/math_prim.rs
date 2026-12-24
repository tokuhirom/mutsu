//! Shared numeric formulas for routine and method dispatch.

use crate::value::{RuntimeError, Value};

/// Whether the square root and the logarithm of a negative number are
/// `Complex`: they are from language revision 6.e on, and `NaN` before it.
// Cost: O(1).
pub(crate) fn negative_domain_is_complex() -> bool {
    crate::parser::current_language_version_starts_with("6.e")
}

/// The natural logarithm of a real number.
// Cost: O(1).
pub(crate) fn log(x: f64) -> Value {
    log_scaled(x, 1.0)
}

/// The square root of a real number.
// Cost: O(1).
pub(crate) fn sqrt(x: f64) -> Value {
    if x < 0.0 && negative_domain_is_complex() {
        return Value::complex(0.0, super::arith::sqrt_real(-x));
    }
    Value::num(super::arith::sqrt_real(x))
}

/// `log(x) / divisor`.
// Cost: O(1).
fn log_scaled(x: f64, divisor: f64) -> Value {
    if x < 0.0 && negative_domain_is_complex() {
        return Value::complex((-x).ln() / divisor, std::f64::consts::PI / divisor);
    }
    Value::num(x.ln() / divisor)
}

// Cost: O(1).
pub(crate) fn log10(x: f64) -> Value {
    log_scaled(x, 10.0f64.ln())
}

/// `log2` the way Rakudo computes it, `log(x) / log(2)`: the correctly
/// rounded `f64::log2` differs from it in the last digit (`3.log2`).
// Cost: O(1).
pub(crate) fn log2(x: f64) -> Value {
    log_scaled(x, 2.0f64.ln())
}

// Cost: O(1).
pub(crate) fn atanh(x: f64) -> Value {
    if x == 1.0 {
        return Value::num(f64::INFINITY);
    }
    log_scaled((1.0 + x) / (1.0 - x), 2.0)
}

/// The real inverse-hyperbolic forms that use a reciprocal. Zero produces
/// the same lazy divide-by-zero Failure as `1 / x` in Raku.
// Cost: O(1).
pub(crate) fn inverse_hyperbolic_reciprocal(method: &str, x: f64) -> Value {
    if x == 0.0 {
        return RuntimeError::divide_by_zero_failure(Some(Value::int(1)), Some("/"));
    }
    let reciprocal = 1.0 / x;
    if method == "acotanh" {
        return atanh(reciprocal);
    }
    Value::num(match method {
        "asech" => (reciprocal + (reciprocal * reciprocal - 1.0).sqrt()).ln(),
        "acosech" => (reciprocal + (reciprocal * reciprocal + 1.0).sqrt()).ln(),
        _ => f64::NAN,
    })
}

/// The Failure shared by real and complex inverse-hyperbolic zero paths.
// Cost: O(1).
pub(crate) fn reciprocal_divide_by_zero_failure() -> Value {
    RuntimeError::divide_by_zero_failure(Some(Value::int(1)), Some("/"))
}

/// `x.log(base)`: `log x / log base`, so a zero `x` is `-Inf` and a base of
/// `1` divides by zero (a `Failure`).
// Cost: O(1).
pub(crate) fn log_base(x: f64, base: f64) -> Value {
    if base < 0.0 && negative_domain_is_complex() {
        // `log x / log base`, both maybe Complex.
        let ((a, b), (c, d)) = (complex_log(x), complex_log(base));
        let norm = c * c + d * d;
        return Value::complex((a * c + b * d) / norm, (b * c - a * d) / norm);
    }
    let (numerator, denominator) = (x.ln(), base.ln());
    if denominator == 0.0 {
        return crate::value::RuntimeError::divide_by_zero_failure(
            Some(Value::num(numerator)),
            Some("/"),
        );
    }
    log_scaled(x, denominator)
}

/// The logarithm of a real number as real and imaginary part.
// Cost: O(1).
fn complex_log(x: f64) -> (f64, f64) {
    let angle = if x < 0.0 { std::f64::consts::PI } else { 0.0 };
    (x.abs().ln(), angle)
}
