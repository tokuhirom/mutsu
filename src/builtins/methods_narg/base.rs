use crate::value::{RuntimeError, Value, ValueView};

pub(crate) fn parse_radix_checked(arg: &Value) -> Option<Result<u32, RuntimeError>> {
    match arg.view() {
        ValueView::Int(r) => {
            if (2..=36).contains(&r) {
                Some(Ok(r as u32))
            } else {
                Some(Err(RuntimeError::new(
                    "X::OutOfRange: base requires radix 2..36",
                )))
            }
        }
        ValueView::Str(s) => match s.parse::<u32>() {
            Ok(r) if (2..=36).contains(&r) => Some(Ok(r)),
            Ok(_) => Some(Err(RuntimeError::new(
                "X::OutOfRange: base requires radix 2..36",
            ))),
            _ => None,
        },
        _ => None,
    }
}

/// Specifies how many fractional digits to produce in base conversion.
pub(crate) enum BaseDigits {
    /// Auto-detect: scale to denominator size, minimum 6 (default for 1-arg .base)
    Auto,
    /// Exact number of digits (from explicit integer argument)
    Fixed(u32),
    /// Whatever: produce digits until remainder is 0 (no rounding)
    Whatever,
}

/// Convert a rational number n/d to a string in the given base.
pub(crate) fn rat_to_base(n: i64, d: i64, radix: u32, digits_mode: BaseDigits) -> String {
    rat_to_base_wide(i128::from(n), i128::from(d), radix, digits_mode)
}

/// [`rat_to_base`] over 128-bit components, for a `Rat`/`FatRat` whose
/// numerator or denominator no longer fits a machine word (`"0.3333...".FatRat`
/// with twenty digits). Callers keep both below 2**100 so that scaling the
/// remainder by the radix cannot overflow.
// Cost: as `rat_to_base`.
pub(crate) fn rat_to_base_wide(n: i128, d: i128, radix: u32, digits_mode: BaseDigits) -> String {
    if d == 0 {
        return if n > 0 {
            "Inf".to_string()
        } else if n < 0 {
            "-Inf".to_string()
        } else {
            "NaN".to_string()
        };
    }
    let negative = (n < 0) != (d < 0);
    let mut num = n.unsigned_abs();
    let den = d.unsigned_abs();
    let radix = radix as u128;

    let int_part = num / den;
    num %= den;

    let mut result = if negative {
        "-".to_string()
    } else {
        String::new()
    };
    result.push_str(&int_to_base(int_part as u64, radix as u32));

    if num == 0 {
        if let BaseDigits::Fixed(digits) = digits_mode
            && digits > 0
        {
            result.push('.');
            for _ in 0..digits {
                result.push('0');
            }
        }
        return result;
    }

    // Whatever mode: produce exact digits until remainder is 0
    if matches!(digits_mode, BaseDigits::Whatever) {
        result.push('.');
        let digit_chars = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        // Safety limit to prevent infinite loops for non-terminating fractions
        for _ in 0..100000 {
            num *= radix;
            let digit = num / den;
            result.push(digit_chars[digit as usize] as char);
            num %= den;
            if num == 0 {
                break;
            }
        }
        return result;
    }

    let limit = match digits_mode {
        BaseDigits::Fixed(d) => d,
        BaseDigits::Auto => {
            // For Rat without explicit digits, scale to denominator size with minimum of 6
            let log_den = (den as f64).log(radix as f64).ceil() as u32;
            std::cmp::max(6, log_den)
        }
        BaseDigits::Whatever => unreachable!(),
    };
    if limit == 0 {
        // Round integer part: if fractional part >= 0.5, round up
        if num * 2 >= den {
            // Increment the integer part and rebuild
            let rounded_int = int_part + 1;
            let mut rounded_result = if negative {
                "-".to_string()
            } else {
                String::new()
            };
            rounded_result.push_str(&int_to_base(rounded_int as u64, radix as u32));
            return rounded_result;
        }
        return result;
    }

    result.push('.');
    let digit_chars = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    let mut frac_digits = Vec::new();
    let is_auto = matches!(digits_mode, BaseDigits::Auto);
    for _ in 0..limit {
        num *= radix;
        let digit = num / den;
        frac_digits.push(digit as u8);
        num %= den;
        if num == 0 && is_auto {
            break;
        }
    }
    // Round last digit if we have a remainder
    let mut int_carry = false;
    if num > 0 && !frac_digits.is_empty() && num * 2 >= den {
        let mut carry = true;
        for d in frac_digits.iter_mut().rev() {
            if carry {
                *d += 1;
                if *d >= radix as u8 {
                    *d = 0;
                } else {
                    carry = false;
                }
            }
        }
        if carry {
            // Carry propagated past all fractional digits (e.g., 0.9 -> 1.0)
            int_carry = true;
        }
    }
    if int_carry {
        // Rebuild result with incremented integer part
        let rounded_int = int_part + 1;
        result.clear();
        if negative {
            result.push('-');
        }
        result.push_str(&int_to_base(rounded_int as u64, radix as u32));
        result.push('.');
        for _ in 0..frac_digits.len() {
            result.push('0');
        }
    } else {
        for d in &frac_digits {
            result.push(digit_chars[*d as usize] as char);
        }
    }
    // Rounding the last digit can leave zeroes that say nothing:
    // `0.1.base(2)` is `0.00011`.
    if is_auto {
        return strip_trailing_base_zeroes(&result);
    }
    result
}

/// `.base($radix, $digits?, :no-trailing-zeroes)`.
///
/// The adverb is Rakudo's, and it is declared on **`Rational.base` only**:
/// `255.base(16, 4, :no-trailing-zeroes)` is still `"FF.0000"` and
/// `2.5e0.base(10, 5, :no-trailing-zeroes)` still `"2.50000"`, while
/// `0.5.base(10, 5, :no-trailing-zeroes)` is `"0.5"` and
/// `1.0.base(10, 5, :no-trailing-zeroes)` is `"1"` -- when every fractional
/// digit goes, so does the radix point (all measured against `raku`).
///
/// This is an interceptor, in front of the arity cascade, for the reason the
/// other `native_*_with_options` helpers are: the cascade picks its arm by
/// argument count, so the three-argument call never reaches a 2-ary `base`.
/// Returns `None` when the adverb is absent, so the ordinary forms keep their
/// existing arms.
pub(crate) fn native_base_with_options(
    target: &Value,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    let mut no_trailing_zeroes = None;
    let mut positional: Vec<&Value> = Vec::with_capacity(args.len());
    for arg in args {
        if arg.is_string_pair_value()
            && let ValueView::Pair(key, value) = arg.view()
            && key.as_str() == "no-trailing-zeroes"
        {
            no_trailing_zeroes = Some(value.truthy());
            continue;
        }
        positional.push(arg);
    }
    let strip = no_trailing_zeroes?;
    let radix = parse_radix_checked(positional.first().copied()?)?;
    let radix = match radix {
        Ok(r) => r,
        Err(e) => return Some(Err(e)),
    };
    let digits_mode = match positional.get(1).copied().map(Value::view) {
        None => BaseDigits::Auto,
        Some(ValueView::Int(d)) if d >= 0 => BaseDigits::Fixed(d as u32),
        Some(ValueView::Whatever) => BaseDigits::Whatever,
        Some(_) => return None,
    };
    if positional.len() > 2 {
        return None;
    }
    // Only a Rational honours the adverb; everything else keeps the plain
    // answer, which is what the ordinary arms already produce.
    let (n, d, rational) = match target.view() {
        ValueView::Rat(n, d) | ValueView::FatRat(n, d) => (n, d, true),
        ValueView::Int(i) => (i, 1, false),
        ValueView::Num(f) if f.is_finite() => {
            let digits = match digits_mode {
                BaseDigits::Fixed(d) => Some(d),
                BaseDigits::Auto | BaseDigits::Whatever => None,
            };
            return Some(Ok(Value::str(num_to_base(f, radix, digits))));
        }
        ValueView::Num(f) => {
            let (n, d) = f64_to_rat(f);
            (n, d, false)
        }
        _ => return None,
    };
    let rendered = rat_to_base(n, d, radix, digits_mode);
    if !(strip && rational) {
        return Some(Ok(Value::str(rendered)));
    }
    Some(Ok(Value::str(strip_trailing_base_zeroes(&rendered))))
}

/// Drop the trailing zero digits of a base-rendered fraction, and the radix
/// point with them when nothing is left after it.
fn strip_trailing_base_zeroes(rendered: &str) -> String {
    let Some(point) = rendered.find('.') else {
        return rendered.to_string();
    };
    let trimmed = rendered[point + 1..].trim_end_matches('0');
    if trimmed.is_empty() {
        rendered[..point].to_string()
    } else {
        format!("{}.{}", &rendered[..point], trimmed)
    }
}

fn int_to_base(mut n: u64, radix: u32) -> String {
    if n == 0 {
        return "0".to_string();
    }
    let digits = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    let mut buf = Vec::new();
    while n > 0 {
        buf.push(digits[(n % radix as u64) as usize]);
        n /= radix as u64;
    }
    buf.reverse();
    String::from_utf8(buf).unwrap()
}

/// `Num.base($radix, $digits)`: the digits of a finite `f64`, the way rakudo's
/// `Real.base` produces them for a `Num`. The fraction is read digit by digit
/// in floating point (`$frac * $radix`), so a power-of-two radix renders the
/// exact binary value (`log(2).base(16, 14)` is `0.B17217F7D1CF78`) and a
/// decimal one stops where the double's decimal reading does
/// (`0.1e0.base(10, 20)` is `0.1` padded). With no digit count (or `*`) at
/// most `1e8.log($radix)` digits are produced, stopping early when the
/// fraction runs out. The last digit is rounded half up, carrying into the
/// integer part; like rakudo, a carry out of a negative number with no
/// integer part leaves it without its sign (`(-0.5e0).base(10, 0)` is `1`).
// Cost: O(k + b^2), k = fraction digits produced, b = size of the integer
// part in bits.
pub(crate) fn num_to_base(f: f64, radix: u32, digits: Option<u32>) -> String {
    use num_traits::FromPrimitive;
    debug_assert!(f.is_finite() && (2..=36).contains(&radix));
    let prec = digits.unwrap_or_else(|| 100_000_000u32.ilog(radix));
    let base = f64::from(radix);
    let mut int_part = num_bigint::BigInt::from_f64(f.trunc()).unwrap_or_default();
    let mut frac = (f - f.trunc()).abs();
    let mut frac_digits: Vec<u32> = Vec::new();
    for _ in 0..prec {
        if digits.is_none() && frac == 0.0 {
            break;
        }
        frac *= base;
        let digit = frac.trunc();
        frac_digits.push(digit as u32);
        frac -= digit;
    }
    if 2.0 * frac >= 1.0 {
        let mut carried_out = true;
        for digit in frac_digits.iter_mut().rev() {
            *digit += 1;
            if *digit < radix {
                carried_out = false;
                break;
            }
            *digit = 0;
        }
        if carried_out {
            int_part += 1;
        }
    }
    let mut text = String::new();
    if f < 0.0 && num_traits::Zero::is_zero(&int_part) {
        text.push('-');
    }
    text.push_str(&crate::builtins::int_to_base(
        &Value::from_bigint(int_part),
        radix,
    ));
    if !frac_digits.is_empty() {
        const DIGITS: &[u8; 36] = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        text.push('.');
        text.extend(frac_digits.iter().map(|&d| DIGITS[d as usize] as char));
    }
    text
}

/// Convert f64 to a rational approximation (numerator, denominator).
pub(crate) fn f64_to_rat(f: f64) -> (i64, i64) {
    if f.is_nan() {
        return (0, 0);
    }
    if f.is_infinite() {
        return if f > 0.0 { (1, 0) } else { (-1, 0) };
    }
    // Multiply by increasing powers of 10 to find exact fraction
    let negative = f < 0.0;
    let f = f.abs();
    let mut den: i64 = 1;
    let mut num = f;
    for _ in 0..18 {
        if (num - num.round()).abs() < 1e-10 {
            break;
        }
        num *= 10.0;
        den *= 10;
    }
    let n = num.round() as i64;
    // Simplify
    let g = gcd_u64(n.unsigned_abs(), den.unsigned_abs());
    let n = n / g as i64;
    let d = den / g as i64;
    if negative { (-n, d) } else { (n, d) }
}

fn gcd_u64(mut a: u64, mut b: u64) -> u64 {
    while b != 0 {
        let t = b;
        b = a % b;
        a = t;
    }
    a
}

/// `Rational.base-repeating`: the digits of `n / d` in `radix` before the
/// repeating part, and the repeating part. One implementation for `Rat` and
/// `FatRat` (whose parts may be big integers).
// Cost: O(k * m), k = fraction digits until a remainder repeats (at most `d`),
// m = the size of the integers.
pub(crate) fn rat_base_repeating(
    n: &num_bigint::BigInt,
    d: &num_bigint::BigInt,
    radix: u32,
) -> (String, String) {
    use num_bigint::BigInt;
    use num_traits::{Signed, ToPrimitive, Zero};
    use std::collections::HashMap;

    if d.is_zero() {
        let text = if n.is_positive() {
            "Inf"
        } else if n.is_negative() {
            "-Inf"
        } else {
            "NaN"
        };
        return (text.to_string(), String::new());
    }
    // An integral value is its decimal `Str` in any radix, as Rakudo's
    // `~self` for a denominator of 1 (`(10/1).base-repeating(16)` is `10`).
    if d.abs() == BigInt::from(1) {
        return ((n * d.signum()).to_string(), String::new());
    }
    let negative = n.is_negative() != d.is_negative();
    let den = d.abs();
    let mut num = n.abs();
    let int_part = &num / &den;
    num %= &den;

    let mut prefix = if negative {
        "-".to_string()
    } else {
        String::new()
    };
    prefix.push_str(&int_part.to_str_radix(radix).to_uppercase());
    if num.is_zero() {
        return (prefix, String::new());
    }
    prefix.push('.');
    let digit_chars = b"0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
    let radix = BigInt::from(radix);
    let render =
        |digits: &[usize]| -> String { digits.iter().map(|&d| digit_chars[d] as char).collect() };
    // The position of each remainder seen: a remainder seen before starts the
    // cycle.
    let mut remainder_positions: HashMap<BigInt, usize> = HashMap::new();
    let mut frac_digits = Vec::new();
    loop {
        if num.is_zero() {
            return (format!("{}{}", prefix, render(&frac_digits)), String::new());
        }
        if let Some(&pos) = remainder_positions.get(&num) {
            return (
                format!("{}{}", prefix, render(&frac_digits[..pos])),
                render(&frac_digits[pos..]),
            );
        }
        remainder_positions.insert(num.clone(), frac_digits.len());
        num *= &radix;
        let digit = (&num / &den).to_usize().unwrap_or(0);
        frac_digits.push(digit);
        num %= &den;
    }
}
