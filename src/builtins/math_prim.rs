//! Shared numeric formulas for routine and method dispatch.

use crate::value::{RuntimeError, Value};

/// Cost: O(1).
pub(crate) fn log10(x: f64) -> f64 {
    x.ln() / 10.0f64.ln()
}

/// `log2` the way Rakudo computes it, `log(x) / log(2)`: the correctly
/// rounded `f64::log2` differs from it in the last digit (`3.log2`).
/// Cost: O(1).
pub(crate) fn log2(x: f64) -> f64 {
    x.ln() / 2.0f64.ln()
}

/// Cost: O(1).
pub(crate) fn atanh(x: f64) -> f64 {
    0.5 * ((1.0 + x) / (1.0 - x)).ln()
}

/// The real inverse-hyperbolic forms that use a reciprocal. Zero produces
/// the same lazy divide-by-zero Failure as `1 / x` in Raku.
// Cost: O(1).
pub(crate) fn inverse_hyperbolic_reciprocal(method: &str, x: f64) -> Value {
    if x == 0.0 {
        return RuntimeError::divide_by_zero_failure(Some(Value::int(1)), Some("/"));
    }
    let reciprocal = 1.0 / x;
    Value::num(match method {
        "asech" => (reciprocal + (reciprocal * reciprocal - 1.0).sqrt()).ln(),
        "acosech" => (reciprocal + (reciprocal * reciprocal + 1.0).sqrt()).ln(),
        "acotanh" => atanh(reciprocal),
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
    let (numerator, denominator) = (x.ln(), base.ln());
    if denominator == 0.0 {
        return crate::value::RuntimeError::divide_by_zero_failure(
            Some(Value::num(numerator)),
            Some("/"),
        );
    }
    Value::num(numerator / denominator)
}
