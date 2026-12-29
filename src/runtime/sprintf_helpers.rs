use crate::value::{Value, ValueView};
use num_bigint::BigInt;

/// Format a float value for %f/%F specifiers.
pub(super) fn format_float_fixed(f: f64, p: usize, plus_sign: bool, space_flag: bool) -> String {
    if f.is_infinite() || f.is_nan() {
        format_inf_nan(f, plus_sign, space_flag)
    } else {
        let is_neg = f.is_sign_negative() && (f != 0.0 || f.is_sign_negative());
        let prefix = sign_prefix(is_neg, plus_sign, space_flag);
        let abs = f.abs();
        format!("{}{:.*}", prefix, p, abs)
    }
}

/// Convert a finite f64 to an exact rational (numer/denom) via its shortest
/// round-trippable decimal representation. Rust's `{}` formatting never uses
/// scientific notation for f64, so the string is always positional.
fn f64_to_rational(f: f64) -> (BigInt, BigInt) {
    let s = format!("{f}");
    let (is_neg, digits) = match s.strip_prefix('-') {
        Some(rest) => (true, rest),
        None => (false, s.as_str()),
    };
    let (int_part, frac_part) = match digits.split_once('.') {
        Some((i, fr)) => (i, fr),
        None => (digits, ""),
    };
    let combined = format!("{int_part}{frac_part}");
    let mut numer = combined
        .parse::<BigInt>()
        .unwrap_or_else(|_| BigInt::from(0));
    if is_neg {
        numer = -numer;
    }
    let denom = num_traits::pow::pow(BigInt::from(10), frac_part.len());
    (numer, denom)
}

/// Extract an exact rational `(numer, denom)` from a numeric sprintf argument,
/// together with a `neg_zero` flag (for `-0.0` / a `"-..."` string whose value
/// rounds to zero). Returns None for non-numeric arguments. Shared by the `%f`
/// and `%e` exact-rounding paths.
fn extract_rational(arg: Option<&Value>) -> Option<(BigInt, BigInt, bool)> {
    let (numer, denom) = match arg.map(Value::view) {
        Some(ValueView::Rat(n, d)) if d != 0 => (BigInt::from(n), BigInt::from(d)),
        Some(ValueView::FatRat(n, d)) if d != 0 => (BigInt::from(n), BigInt::from(d)),
        Some(ValueView::BigRat(n, d)) if d != &num_bigint::BigInt::from(0) => {
            (n.clone(), d.clone())
        }
        // An integer a `Num` does not hold exactly is rounded to one, as
        // rakudo's float directives do.
        Some(ValueView::Int(i)) if i.unsigned_abs() > 1 << 53 => f64_to_rational(i as f64),
        Some(ValueView::Int(i)) => (BigInt::from(i), BigInt::from(1)),
        Some(ValueView::Num(f)) if f.is_finite() => f64_to_rational(f),
        Some(ValueView::Str(s)) => match s.trim().parse::<f64>() {
            Ok(f) if f.is_finite() => f64_to_rational(f),
            _ => return None,
        },
        _ => return None,
    };
    let neg_zero = matches!(arg.map(Value::view), Some(ValueView::Num(f)) if f.is_sign_negative())
        || matches!(arg.map(Value::view), Some(ValueView::Str(s)) if s.trim().starts_with('-'));
    Some((numer, denom, neg_zero))
}

/// Number of decimal digits in a non-negative `BigInt` (`0` has 1 digit).
fn ndigits(x: &BigInt) -> i32 {
    x.to_string().trim_start_matches('-').len() as i32
}

/// Compare `numer/denom` (with `numer, denom > 0`) against `10^e`, returning the
/// `Ordering` of the value relative to that power of ten. Uses cross-
/// multiplication so no fractional powers are needed.
fn cmp_value_pow10(numer: &BigInt, denom: &BigInt, e: i32) -> std::cmp::Ordering {
    if e >= 0 {
        numer.cmp(&(denom * num_traits::pow::pow(BigInt::from(10), e as usize)))
    } else {
        (numer * num_traits::pow::pow(BigInt::from(10), (-e) as usize)).cmp(denom)
    }
}

/// `floor(log10(numer/denom))` for a strictly-positive rational, computed
/// exactly with `BigInt` arithmetic.
fn floor_log10(numer: &BigInt, denom: &BigInt) -> i32 {
    let mut e = ndigits(numer) - ndigits(denom);
    while cmp_value_pow10(numer, denom, e) == std::cmp::Ordering::Less {
        e -= 1;
    }
    while cmp_value_pow10(numer, denom, e + 1) != std::cmp::Ordering::Less {
        e += 1;
    }
    e
}

/// Render `abs_numer/denom` (a non-negative rational) as a fixed-point string
/// with exactly `p` fractional digits, rounding half away from zero. A carry out
/// of the fractional part propagates into the integer part (so
/// `9.995` with `p == 2` becomes `"10.00"`, not `"9.99"`), but the result is
/// never re-normalized — the caller decides what to do with a mantissa that grew
/// past its expected range (the `%e` path deliberately keeps `10.00e+00`).
fn format_rational_fixed_abs(abs_numer: &BigInt, denom: &BigInt, p: usize) -> String {
    let int_part = abs_numer / denom;
    let remainder = abs_numer % denom;
    if p == 0 {
        let doubled = &remainder * BigInt::from(2);
        let rounded = if doubled >= *denom {
            &int_part + BigInt::from(1)
        } else {
            int_part
        };
        return rounded.to_string();
    }
    let scale = num_traits::pow::pow(BigInt::from(10), p);
    let scaled_remainder = &remainder * &scale;
    let frac_digits = &scaled_remainder / denom;
    let frac_remainder = &scaled_remainder % denom;
    let doubled_frac = &frac_remainder * BigInt::from(2);
    let (final_int, final_frac) = if doubled_frac >= *denom {
        let rounded_frac = &frac_digits + BigInt::from(1);
        if rounded_frac >= scale {
            (&int_part + BigInt::from(1), BigInt::from(0))
        } else {
            (int_part, rounded_frac)
        }
    } else {
        (int_part, frac_digits)
    };
    let frac_str = format!("{:0>width$}", final_frac, width = p);
    format!("{final_int}.{frac_str}")
}

/// Format a numeric value for %f with exact precision (avoids f64 half-to-even
/// rounding). Uses round-half-away-from-zero like Rakudo. For Num arguments the
/// f64 is first converted to its exact shortest-decimal rational so that e.g.
/// `sprintf("%.2f", 1.005e0)` yields `1.01`, matching Rakudo.
/// Returns None if the argument is not numeric.
pub(super) fn format_rat_fixed(
    arg: Option<&Value>,
    p: usize,
    plus_sign: bool,
    space_flag: bool,
) -> Option<String> {
    let (numer, denom, neg_zero) = extract_rational(arg)?;
    let is_neg = numer < BigInt::from(0) || (numer == BigInt::from(0) && neg_zero);
    let prefix = sign_prefix(is_neg, plus_sign, space_flag);
    let abs_numer = if is_neg { -&numer } else { numer };
    let body = format_rational_fixed_abs(&abs_numer, &denom, p);
    Some(format!("{prefix}{body}"))
}

/// Format a numeric value for %e/%E with exact precision, matching Rakudo's
/// scientific formatting. The exponent is `floor(log10(|value|))` of the
/// *original* value; the mantissa is `|value| / 10^exp` rendered as a
/// fixed-point number with `p` fractional digits, rounded half away from zero.
/// Crucially, Rakudo does NOT re-normalize a mantissa that a rounding carry
/// pushed to `10` or beyond, so `sprintf("%.2e", 9.995)` is `"10.00e+00"`, not
/// `"1.00e+01"`. Returns None if the argument is not numeric.
pub(super) fn format_rat_sci(
    arg: Option<&Value>,
    p: usize,
    plus_sign: bool,
    space_flag: bool,
    upper: bool,
) -> Option<String> {
    let (numer, denom, neg_zero) = extract_rational(arg)?;
    let is_neg = numer < BigInt::from(0) || (numer == BigInt::from(0) && neg_zero);
    let prefix = sign_prefix(is_neg, plus_sign, space_flag);
    let abs_numer = if is_neg { -&numer } else { numer };
    let e_char = if upper { 'E' } else { 'e' };
    if abs_numer == BigInt::from(0) {
        let mantissa = if p == 0 {
            "0".to_string()
        } else {
            format!("0.{}", "0".repeat(p))
        };
        return Some(format!("{prefix}{mantissa}{e_char}+00"));
    }
    let exp = floor_log10(&abs_numer, &denom);
    // mantissa = |value| / 10^exp, kept exact as a rational.
    let (mant_numer, mant_denom) = if exp >= 0 {
        (
            abs_numer,
            &denom * num_traits::pow::pow(BigInt::from(10), exp as usize),
        )
    } else {
        (
            &abs_numer * num_traits::pow::pow(BigInt::from(10), (-exp) as usize),
            denom,
        )
    };
    let mantissa = format_rational_fixed_abs(&mant_numer, &mant_denom, p);
    let exp_sign = if exp >= 0 { '+' } else { '-' };
    Some(format!(
        "{prefix}{mantissa}{e_char}{exp_sign}{:02}",
        exp.unsigned_abs()
    ))
}

/// Format a non-negative float using %g/%G rules:
/// - Use %e/%E if exponent >= precision, or exponent < -min(precision + 1, 4)
///   (Rakudo switches to exponent form earlier than C for precision 1 and 2:
///   `%.2g` of 0.00012 is `1.2e-04`)
/// - Otherwise use %f
/// - Precision specifies total significant digits
/// - Trailing zeros are removed (unless # flag is set)
pub(super) fn format_g(abs: f64, prec: usize, upper: bool, hash_flag: bool) -> String {
    // Determine exponent
    let exp = if abs == 0.0 {
        0i32
    } else {
        abs.log10().floor() as i32
    };
    let low_limit = (prec as i32 + 1).min(4);
    let use_sci = exp < -low_limit || exp >= prec as i32;
    if use_sci {
        // Scientific notation with (prec-1) decimal digits
        let decimal_digits = prec.saturating_sub(1);
        let raw = format!("{:.*e}", decimal_digits, abs);
        let normalized = normalize_sci_exponent(&raw);
        // Replace 'e' with correct case
        let normalized = if upper {
            normalized.replacen('e', "E", 1)
        } else {
            normalized
        };
        if hash_flag {
            normalized
        } else {
            strip_trailing_zeros_sci(&normalized)
        }
    } else {
        // Fixed notation with (prec - 1 - exp) decimal places
        let decimal_digits = if prec as i32 > exp + 1 {
            (prec as i32 - exp - 1) as usize
        } else {
            0
        };
        let raw = format!("{:.*}", decimal_digits, abs);
        if hash_flag {
            raw
        } else {
            strip_trailing_zeros_fixed(&raw)
        }
    }
}

/// Strip trailing zeros after decimal point in fixed notation.
/// "3.1400" -> "3.14", "3.0" -> "3", "100" -> "100"
fn strip_trailing_zeros_fixed(s: &str) -> String {
    if s.contains('.') {
        let trimmed = s.trim_end_matches('0');
        if let Some(without_dot) = trimmed.strip_suffix('.') {
            without_dot.to_string()
        } else {
            trimmed.to_string()
        }
    } else {
        s.to_string()
    }
}

/// Strip trailing zeros in scientific notation mantissa.
/// "3.1400e+02" -> "3.14e+02", "3.0000e+02" -> "3e+02"
fn strip_trailing_zeros_sci(s: &str) -> String {
    let e_pos = s.rfind('e').or_else(|| s.rfind('E'));
    if let Some(pos) = e_pos {
        let mantissa = &s[..pos];
        let exp_part = &s[pos..];
        if mantissa.contains('.') {
            let trimmed = mantissa.trim_end_matches('0');
            if let Some(without_dot) = trimmed.strip_suffix('.') {
                format!("{}{}", without_dot, exp_part)
            } else {
                format!("{}{}", trimmed, exp_part)
            }
        } else {
            s.to_string()
        }
    } else {
        s.to_string()
    }
}

/// Format Inf/NaN values consistently across all format specifiers.
/// Raku always uses "Inf", "-Inf", "NaN" regardless of %e/%E/%f/%g/%G.
pub(super) fn format_inf_nan(f: f64, plus_sign: bool, space_flag: bool) -> String {
    let negative = !f.is_nan() && f.is_sign_negative();
    let digits = if f.is_nan() { "NaN" } else { "Inf" };
    format!("{}{digits}", sign_prefix(negative, plus_sign, space_flag))
}

/// Returns the sign prefix for a numeric value.
pub(super) fn sign_prefix(is_neg: bool, plus_sign: bool, space_flag: bool) -> &'static str {
    if is_neg {
        "-"
    } else if plus_sign {
        "+"
    } else if space_flag {
        " "
    } else {
        ""
    }
}

/// The characters (graphemes) of `text`, which is what a field width counts.
// Cost: O(1) amortized per byte; ASCII text without a `\r` is its byte length.
pub(super) fn field_chars(text: &str) -> usize {
    use crate::grapheme_break::UnicodeSegmentation;
    if text.is_ascii() && !text.contains('\r') {
        return text.len();
    }
    text.graphemes(true).count()
}

/// Apply width formatting with proper zero-padding.
pub(super) fn apply_width(
    out: &mut String,
    rendered: &str,
    width_num: usize,
    left_align: bool,
    zero_pad: bool,
    plain_zero: bool,
) {
    let rendered_width = field_chars(rendered);
    if width_num > rendered_width {
        let pad_len = width_num - rendered_width;
        if left_align {
            out.push_str(rendered);
            for _ in 0..pad_len {
                out.push(' ');
            }
        } else if zero_pad {
            if plain_zero {
                for _ in 0..pad_len {
                    out.push('0');
                }
                out.push_str(rendered);
            } else {
                let prefix_len = zero_pad_prefix_len(rendered);
                if prefix_len > 0 {
                    out.push_str(&rendered[..prefix_len]);
                    for _ in 0..pad_len {
                        out.push('0');
                    }
                    out.push_str(&rendered[prefix_len..]);
                } else {
                    for _ in 0..pad_len {
                        out.push('0');
                    }
                    out.push_str(rendered);
                }
            }
        } else {
            for _ in 0..pad_len {
                out.push(' ');
            }
            out.push_str(rendered);
        }
    } else {
        out.push_str(rendered);
    }
}

/// Determine the length of the prefix (sign + base indicator) that should
/// appear before zero-padding.
fn zero_pad_prefix_len(s: &str) -> usize {
    let bytes = s.as_bytes();
    let mut pos = 0;
    if matches!(bytes.first(), Some(b'+' | b'-' | b' ')) {
        pos = 1;
    }
    if pos + 1 < bytes.len() && bytes[pos] == b'0' {
        let next = bytes[pos + 1];
        if next == b'b'
            || next == b'B'
            || next == b'x'
            || next == b'X'
            || next == b'o'
            || next == b'O'
        {
            pos += 2;
        }
    }
    pos
}

/// Handle Raku's quirky behavior when both '-' and '0' flags are present on float specifiers.
pub(super) fn apply_float_minus_zero(out: &mut String, rendered: &str, width: usize) {
    let len = field_chars(rendered);
    if width <= len {
        out.push_str(rendered);
        return;
    }
    let pad_len = width - len;
    let has_sign = matches!(
        rendered.as_bytes().first(),
        Some(b'+') | Some(b'-') | Some(b' ')
    );

    let mut padded = String::with_capacity(width);
    if has_sign {
        padded.push(rendered.chars().next().unwrap());
        for _ in 0..pad_len {
            padded.push('0');
        }
        padded.push_str(&rendered[1..]);
    } else {
        for _ in 0..pad_len {
            padded.push('0');
        }
        padded.push_str(rendered);
    }

    if !has_sign && should_shift_zero(&padded) {
        let mut shifted = String::with_capacity(width);
        shifted.push_str(&padded[1..]);
        shifted.push('0');
        out.push_str(&shifted);
        return;
    }

    out.push_str(&padded);
}

/// Check if a zero-padded float string has a leading zero that can be shifted.
fn should_shift_zero(padded: &str) -> bool {
    if let Some(dot_pos) = padded.find('.') {
        let int_part = &padded[..dot_pos];
        int_part.len() >= 2 && int_part.starts_with('0')
    } else {
        false
    }
}

/// Normalize Rust scientific notation to C-style.
pub(super) fn normalize_sci_exponent(s: &str) -> String {
    let e_marker = if s.contains('E') { 'E' } else { 'e' };
    if let Some(pos) = s.rfind(e_marker) {
        let (mantissa, exp_part) = s.split_at(pos);
        let exp_str = &exp_part[1..];
        let (sign, digits) = if let Some(d) = exp_str.strip_prefix('-') {
            ("-", d)
        } else if let Some(d) = exp_str.strip_prefix('+') {
            ("+", d)
        } else {
            ("+", exp_str)
        };
        let exp_num: i32 = digits.parse().unwrap_or(0);
        format!(
            "{}{}{}{:02}",
            mantissa,
            e_marker,
            sign,
            exp_num.unsigned_abs()
        )
    } else {
        s.to_string()
    }
}
