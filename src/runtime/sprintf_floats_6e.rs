//! The `%e`, `%f` and `%g` directives of the 6.e `sprintf`.
//!
//! 6.e renders the digits C's `printf` does: those of the double itself, not of
//! the shortest decimal that reads back as it, with a tie rounded to the even
//! digit and a carry that reaches the next power of ten counted in the
//! exponent. An `Int` or a rational renders from its exact value. The 6.d
//! directives (`sprintf_helpers`) differ in all three.

use crate::value::{Value, ValueView};
use num_bigint::BigInt;
use num_traits::{One, Signed, Zero};

/// A finite number as an exact fraction of non-negative parts, and its sign,
/// which a negative zero has too.
pub(super) struct ExactNumber {
    numer: BigInt,
    denom: BigInt,
    pub(super) negative: bool,
}

// Cost: O(e), e = the power.
fn pow10(e: usize) -> BigInt {
    num_traits::pow::pow(BigInt::from(10), e)
}

impl ExactNumber {
    // Cost: O(1) big-integer operations.
    fn of_fraction(numer: BigInt, denom: BigInt) -> Self {
        Self {
            negative: numer.is_negative() != denom.is_negative() && !numer.is_zero(),
            numer: numer.abs(),
            denom: denom.abs(),
        }
    }

    /// The value of the double `f`; `None` for an infinity or a NaN.
    // Cost: O(e), e = the binary exponent.
    pub(super) fn of_num(f: f64) -> Option<Self> {
        if !f.is_finite() {
            return None;
        }
        let bits = f.abs().to_bits();
        let field = (bits >> 52) as i32;
        let fraction = bits & ((1u64 << 52) - 1);
        let (mantissa, exponent) = match field {
            0 => (fraction, -1074),
            _ => (fraction | (1u64 << 52), field - 1075),
        };
        let mantissa = BigInt::from(mantissa);
        let shift = exponent.unsigned_abs() as usize;
        let (numer, denom) = match exponent >= 0 {
            true => (mantissa << shift, BigInt::one()),
            false => (mantissa, BigInt::one() << shift),
        };
        Some(Self { numer, denom, negative: f.is_sign_negative() })
    }

    /// The exact value of an integer or a rational; `None` for anything else.
    // Cost: O(d), d = digits of the value.
    pub(super) fn of_exact_value(value: &Value) -> Option<Self> {
        match value.view() {
            ValueView::Int(i) => Some(Self::of_fraction(i.into(), BigInt::one())),
            ValueView::BigInt(i) => Some(Self::of_fraction((**i).clone(), BigInt::one())),
            ValueView::Rat(n, d) | ValueView::FatRat(n, d) if d != 0 => {
                Some(Self::of_fraction(n.into(), d.into()))
            }
            ValueView::BigRat(n, d) if !d.is_zero() => Some(Self::of_fraction(n.clone(), d.clone())),
            _ => None,
        }
    }

    /// The value times `10 ** places`, rounded to an integer, a tie to even.
    // Cost: O(1) big-integer operations on numbers of `places` more digits.
    fn scaled(&self, places: i32) -> BigInt {
        let power = pow10(places.unsigned_abs() as usize);
        let (numer, denom) = match places >= 0 {
            true => (&self.numer * power, self.denom.clone()),
            false => (self.numer.clone(), &self.denom * power),
        };
        let whole = &numer / &denom;
        let twice_rest: BigInt = (&numer - &whole * &denom) * 2;
        let up = match twice_rest.cmp(&denom) {
            std::cmp::Ordering::Less => false,
            std::cmp::Ordering::Equal => (&whole % 2u8).is_one(),
            std::cmp::Ordering::Greater => true,
        };
        if up { whole + 1 } else { whole }
    }

    /// The digits of `%.{places}f`.
    // Cost: O(d), d = digits rendered.
    pub(super) fn fixed(&self, places: usize) -> String {
        let digits = self.scaled(places as i32).to_string();
        if places == 0 {
            return digits;
        }
        let digits = format!("{digits:0>width$}", width = places + 1);
        let (whole, fraction) = digits.split_at(digits.len() - places);
        format!("{whole}.{fraction}")
    }

    /// The mantissa of `%.{places}e` and its power of ten.
    // Cost: O(d), d = digits of the value and rendered.
    fn scientific_parts(&self, places: usize) -> (String, i32) {
        let places_i = places as i32;
        let (digits, exponent) = if self.numer.is_zero() {
            ("0".repeat(places + 1), 0)
        } else {
            // The lengths give the exponent or one less than it: a digit too
            // many says which. So does a carry to the next power of ten.
            let guess = self.numer.to_string().len() as i32 - self.denom.to_string().len() as i32;
            let mut exponent = guess - 1;
            let mut digits = self.scaled(places_i - exponent).to_string();
            while digits.len() > places + 1 {
                exponent += 1;
                digits = self.scaled(places_i - exponent).to_string();
            }
            (digits, exponent)
        };
        match places {
            0 => (digits, exponent),
            _ => (format!("{}.{}", &digits[..1], &digits[1..]), exponent),
        }
    }

    /// The digits of `%.{places}e`.
    // Cost: as `scientific_parts`.
    pub(super) fn scientific(&self, places: usize) -> String {
        let (mantissa, exponent) = self.scientific_parts(places);
        with_exponent(&mantissa, exponent)
    }

    /// The digits of `%.{precision}g`: `alternate` (`#`) keeps the zeros at the
    /// end.
    // Cost: as `scientific_parts`.
    pub(super) fn general(&self, precision: usize, alternate: bool) -> String {
        let precision = precision.max(1);
        let (mantissa, exponent) = self.scientific_parts(precision - 1);
        if exponent < -4 || exponent >= precision as i32 {
            return with_exponent(&without_zeros(mantissa, alternate), exponent);
        }
        let places = (precision as i32 - 1 - exponent) as usize;
        without_zeros(self.fixed(places), alternate)
    }
}

// Cost: O(d), d = digits.
fn without_zeros(mut digits: String, alternate: bool) -> String {
    if !alternate && digits.contains('.') {
        digits.truncate(digits.trim_end_matches('0').trim_end_matches('.').len());
    }
    digits
}

// Cost: O(d), d = digits.
fn with_exponent(mantissa: &str, exponent: i32) -> String {
    let sign = if exponent < 0 { '-' } else { '+' };
    format!("{mantissa}e{sign}{:02}", exponent.unsigned_abs())
}

/// The digits of a finite number under the directive `spec`, one of `eEfFgG`,
/// without its sign. `#` keeps the radix point.
// Cost: O(d), d = digits of the value and rendered.
pub(super) fn render(number: &ExactNumber, spec: char, precision: Option<usize>, alternate: bool) -> String {
    let precision = precision.unwrap_or(6);
    let mut digits = match spec {
        'e' | 'E' => number.scientific(precision),
        'g' | 'G' => number.general(precision, alternate),
        _ => number.fixed(precision),
    };
    if alternate && !digits.contains('.') {
        let at = digits.find('e').unwrap_or(digits.len());
        digits.insert(at, '.');
    }
    if spec.is_ascii_uppercase() {
        digits.make_ascii_uppercase();
    }
    digits
}

#[cfg(test)]
mod tests {
    use super::*;

    fn of(f: f64, spec: char, precision: usize) -> String {
        ExactNumber::of_num(f).map_or_else(String::new, |n| render(&n, spec, Some(precision), false))
    }

    #[test]
    fn a_carry_moves_the_exponent() {
        assert_eq!(of(999_999.99, 'e', 6), "1.000000e+06");
        assert_eq!(of(0.999_999_99, 'e', 6), "1.000000e+00");
        assert_eq!(of(9.9995e-5, 'g', 1), "0.0001");
    }

    #[test]
    fn the_digits_are_the_double_s() {
        assert_eq!(of(0.1, 'f', 20), "0.10000000000000000555");
        assert_eq!(of(5e-324, 'e', 6), "4.940656e-324");
        assert_eq!(of(1e-298, 'e', 16), "9.9999999999999991e-299");
    }

    #[test]
    fn a_tie_goes_to_the_even_digit() {
        assert_eq!(of(2.5, 'f', 0), "2");
        assert_eq!(of(3.5, 'f', 0), "4");
        assert_eq!(of(0.125, 'f', 2), "0.12");
    }
}
