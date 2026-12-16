//! Numeral text shared by the parser and `Str` numification: sign and
//! underscore handling, mantissas, and complex-number spellings. Pure text
//! work with no runtime values, so it lives on the syntax side of the
//! ADR-21905 boundary.

use std::borrow::Cow;

/// Strip leading sign, returning (sign_multiplier, remaining_body).
pub(crate) fn strip_sign(s: &str) -> (i32, &str) {
    if let Some(rest) = s.strip_prefix('-') {
        (-1, rest)
    } else if let Some(rest) = s.strip_prefix('+') {
        (1, rest)
    } else {
        (1, s)
    }
}

/// Validate underscore placement: no leading, trailing, or double underscores.
fn validate_underscores(s: &str) -> bool {
    !(s.starts_with('_') || s.ends_with('_') || s.contains("__"))
}

/// Strip underscores from a string, returning None if underscores are invalid.
///
/// Borrowed when there is nothing to strip. Almost no string reaching the
/// numeric parser contains an underscore, and the parser calls this on every
/// candidate it tries — including the ones it is about to reject — so the
/// unconditional `String` this used to build was the single largest allocation
/// source in `val()` (18% of `Interpreter::new`'s instructions via the `%*ENV`
/// sweep, #7572).
pub(crate) fn strip_underscores(s: &str) -> Option<Cow<'_, str>> {
    if !validate_underscores(s) {
        return None;
    }
    if !s.contains('_') {
        return Some(Cow::Borrowed(s));
    }
    Some(Cow::Owned(s.chars().filter(|&c| c != '_').collect()))
}

/// Parse mantissa for scientific notation (e.g., `123`, `123.01`, `1_2_3.0_1`,
/// `.5` — a leading dot is valid, matching `try_parse_decimal_rat`).
pub(crate) fn parse_mantissa(s: &str) -> Option<f64> {
    if let Some(dot_pos) = s.find('.') {
        let int_str = &s[..dot_pos];
        let frac_str = &s[dot_pos + 1..];
        if frac_str.is_empty() {
            return None;
        }
        let int_clean = strip_underscores(int_str)?;
        let frac_clean = strip_underscores(frac_str)?;
        let int_clean = if int_clean.is_empty() {
            Cow::Borrowed("0")
        } else {
            int_clean
        };
        if !int_clean.chars().all(|c| c.is_ascii_digit()) {
            return None;
        }
        if frac_clean.is_empty() || !frac_clean.chars().all(|c| c.is_ascii_digit()) {
            return None;
        }
        let combined = format!("{}.{}", int_clean, frac_clean);
        combined.parse().ok()
    } else {
        let clean = strip_underscores(s)?;
        if clean.is_empty() || !clean.chars().all(|c| c.is_ascii_digit()) {
            return None;
        }
        clean.parse().ok()
    }
}

// Cost: O(n), n = length of `s`.
/// Parse complex number text like `1+2i`, `-1-2i`, `3+Inf\i`, `42i`, `42\i`
/// into `(re, im)`, and report whether the text carried an explicit real part
/// (`3+4i` vs. `4i`). Shared by `Str` numification and the `<...>`
/// quote-words allomorph parser so both accept exactly the same spellings.
pub(crate) fn parse_complex_text(s: &str) -> Option<((f64, f64), bool)> {
    // Must end with 'i' (or `\i`)
    if !s.ends_with('i') {
        return None;
    }

    // Check for `\i` suffix (backslash before i)
    let has_backslash_i = s.len() >= 2 && s.as_bytes()[s.len() - 2] == b'\\';
    let without_i = if has_backslash_i {
        &s[..s.len() - 2]
    } else {
        &s[..s.len() - 1]
    };

    if let Some(split) = find_complex_split(without_i) {
        // Has both real and imaginary parts: "42+34i", "-1-2i", etc.
        let real_str = &without_i[..split];
        let imag_str = &without_i[split..]; // includes the sign

        // Parse real part
        let real_val = parse_real_component(real_str)?;

        // Parse imaginary part (strip leading sign)
        let (imag_sign, imag_body) = strip_sign(imag_str);
        // The split sign is the imaginary part's only sign: "0--1i" and
        // "0+-Inf\i" are not numbers.
        if imag_body.starts_with(['+', '-']) {
            return None;
        }
        let imag_val = if imag_body.is_empty() {
            // A bare "+i"/"-i" imaginary part ("3+i", "10-i") is rejected, as
            // in Rakudo: the coefficient is mandatory (#9731).
            return None;
        } else if imag_body == "Inf" || imag_body == "NaN" {
            // Inf/NaN as imaginary component requires `\i` suffix
            if !has_backslash_i {
                return None;
            }
            if imag_body == "Inf" {
                f64::INFINITY
            } else {
                f64::NAN
            }
        } else {
            parse_real_component_to_f64(imag_body)?
        };
        let imag_val = if imag_sign < 0 { -imag_val } else { imag_val };
        Some(((real_val, imag_val), true))
    } else {
        // Pure imaginary: "42i", "-3.5i", "4_2i", "Inf\i", etc.
        let (imag_sign, imag_body) = strip_sign(without_i);
        let imag_val = if imag_body.is_empty() {
            // A lone "i"/"+i"/"-i" is rejected, as in Rakudo: the coefficient
            // is mandatory (#9731).
            return None;
        } else if imag_body == "Inf" {
            if has_backslash_i {
                f64::INFINITY
            } else {
                return None;
            }
        } else if imag_body == "NaN" {
            if has_backslash_i {
                f64::NAN
            } else {
                return None;
            }
        } else {
            parse_real_component_to_f64(imag_body)?
        };
        let imag_val = if imag_sign < 0 { -imag_val } else { imag_val };
        Some(((0.0, imag_val), false))
    }
}

/// Find the index where the imaginary part starts (a `+` or `-` not part of exponent).
fn find_complex_split(s: &str) -> Option<usize> {
    let bytes = s.as_bytes();
    let mut i = 1; // skip position 0 (could be sign of real part)
    while i < bytes.len() {
        if (bytes[i] == b'+' || bytes[i] == b'-')
            && i > 0
            && bytes[i - 1] != b'e'
            && bytes[i - 1] != b'E'
        {
            return Some(i);
        }
        i += 1;
    }
    None
}

/// Parse a real component (for Complex) to an `f64`.
fn parse_real_component(s: &str) -> Option<f64> {
    if s == "Inf" || s == "+Inf" {
        return Some(f64::INFINITY);
    }
    if s == "-Inf" {
        return Some(f64::NEG_INFINITY);
    }
    // Rakudo accepts an unsigned `NaN` real part (`"NaN+0i"`) but not `-NaN`.
    if s == "NaN" {
        return Some(f64::NAN);
    }
    parse_real_component_to_f64(s)
}

/// Parse a real component string to f64.
fn parse_real_component_to_f64(s: &str) -> Option<f64> {
    let (sign, body) = strip_sign(s);

    // Scientific notation
    if let Some(e_pos) = body.find(['e', 'E']) {
        let mantissa_str = &body[..e_pos];
        let exp_str = &body[e_pos + 1..];
        if exp_str.is_empty() {
            return None;
        }
        let mantissa = parse_mantissa(mantissa_str)?;
        let (exp_sign, exp_body) = strip_sign(exp_str);
        let exp_clean = strip_underscores(exp_body)?;
        if exp_clean.is_empty() {
            return None;
        }
        let exp_val: i32 = exp_clean.parse().ok()?;
        let exp = exp_sign * exp_val;
        // Parse the full normalized string for best precision.
        let mantissa_clean = mantissa_str.replace('_', "");
        let full_str = format!("{}e{}", mantissa_clean, exp);
        let result = if let Ok(f) = full_str.parse::<f64>() {
            f
        } else {
            mantissa * 10f64.powi(exp)
        };
        return Some(if sign < 0 { -result } else { result });
    }

    // Decimal
    if body.contains('.') {
        let dot_pos = body.find('.')?;
        let int_str = &body[..dot_pos];
        let frac_str = &body[dot_pos + 1..];
        if frac_str.is_empty() {
            return None;
        }
        let int_clean = strip_underscores(int_str)?;
        let frac_clean = strip_underscores(frac_str)?;
        let combined = format!("{}.{}", int_clean, frac_clean);
        let v: f64 = combined.parse().ok()?;
        return Some(if sign < 0 { -v } else { v });
    }

    // Plain integer
    let clean = strip_underscores(body)?;
    if clean.is_empty() || !clean.chars().all(|c| c.is_ascii_digit()) {
        // Try "Inf"
        if clean == "Inf" {
            return Some(if sign < 0 {
                f64::NEG_INFINITY
            } else {
                f64::INFINITY
            });
        }
        return None;
    }
    let v: f64 = clean.parse().ok()?;
    Some(if sign < 0 { -v } else { v })
}
