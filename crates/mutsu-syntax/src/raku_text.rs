//! `.raku` spellings of plain strings and floats, shared by the parser's
//! RakuAST rendering and the runtime's `.raku`.

/// Escape a string the way Rakudo's `Str.raku` does: wrap in double quotes,
/// backslash the sigil/interpolation metacharacters, map the named control
/// escapes (`\0 \b \t \n \r`), and render every other control character
/// (Unicode category Cc: U+0000-U+001F, U+007F-U+009F) as `\x[HEX]` with
/// upper-case, no-leading-zero hex. A grapheme that would not round-trip
/// written out -- one led by a `Prepend` codepoint (it would join the closing
/// quote or the text after it), or one led by a combiner with no base (at the
/// start, or after a control or format character) -- is written as the codepoints of
/// the whole grapheme, `\x[600,62]`. Everything else passes through as-is.
// Cost: O(n), n = chars of `s`.
pub fn escape_raku_str(s: &str) -> String {
    use crate::grapheme_break::{UnicodeSegmentation, is_prepend};
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    // Whether the output so far ends where no grapheme can continue: the
    // opening quote, a control or a format character (U+00AD, U+200B).
    let mut at_break = true;
    for grapheme in s.graphemes(true) {
        let Some(first) = grapheme.chars().next() else {
            continue;
        };
        if is_prepend(first) || (at_break && needs_base(first)) {
            let codepoints: Vec<String> = grapheme
                .chars()
                .map(|c| format!("{:X}", c as u32))
                .collect();
            out.push_str("\\x[");
            out.push_str(&codepoints.join(","));
            out.push(']');
            at_break = false;
            continue;
        }
        for c in grapheme.chars() {
            push_raku_char(&mut out, c);
        }
        at_break = grapheme.chars().last().is_some_and(ends_grapheme);
    }
    out.push('"');
    out
}

/// Whether `c` is a combiner, which alone would join what is written before it.
/// The Thai and Lao vowels AM join too, but are letters that stand alone.
// Cost: O(1).
fn needs_base(c: char) -> bool {
    !c.is_control()
        && !matches!(c, '\u{E33}' | '\u{EB3}')
        && crate::grapheme_break::extends_previous(c)
}

/// Whether no combiner joins the character `c`.
// Cost: O(1).
fn ends_grapheme(c: char) -> bool {
    use crate::grapheme_break::UnicodeSegmentation;
    if c.is_ascii() {
        return c.is_control();
    }
    let probe: String = [c, '\u{301}'].into_iter().collect();
    probe.graphemes(true).nth(1).is_some()
}

/// One character of a `Str.raku` body, escaped as needed.
// Cost: O(1).
fn push_raku_char(out: &mut String, c: char) {
    match c {
        '\\' => out.push_str("\\\\"),
        '"' => out.push_str("\\\""),
        '$' => out.push_str("\\$"),
        '@' => out.push_str("\\@"),
        '%' => out.push_str("\\%"),
        '&' => out.push_str("\\&"),
        '{' => out.push_str("\\{"),
        '\0' => out.push_str("\\0"),
        '\u{8}' => out.push_str("\\b"),
        '\t' => out.push_str("\\t"),
        '\n' => out.push_str("\\n"),
        '\r' => out.push_str("\\r"),
        c if c.is_control() => out.push_str(&format!("\\x[{:X}]", c as u32)),
        c => out.push(c),
    }
}

/// Format an f64 in Raku's Num.raku style: a finite value always includes
/// 'e' -- the shortest natural string representation, then 'e0' appended if
/// it has no exponent -- while `NaN`, `Inf` and `-Inf` are spelled bare.
/// Examples: 42e0 → "42e0", 1.5e0 → "1.5e0", 0.1e0 → "0.1e0",
///           2.026887777243374e-48 → "2.026887777243374e-48", Inf → "Inf"
pub fn format_num_raku(f: f64) -> String {
    if !f.is_finite() {
        return format_num_str(f);
    }
    if f == 0.0 {
        return if f.is_sign_negative() {
            "-0e0".to_string()
        } else {
            "0e0".to_string()
        };
    }

    // Use format_num_str to get the natural Raku string form,
    // then ensure 'e' is present.
    let s = format_num_str(f);
    if s.contains('e') || s.contains('E') {
        s.replace('E', "e")
    } else {
        format!("{}e0", s)
    }
}

/// Format an f64 as Raku's Num.Str would: shortest representation that
/// round-trips, using scientific notation only for very large/small values.
fn format_num_str(f: f64) -> String {
    if f.is_nan() {
        return "NaN".to_string();
    }
    if f.is_infinite() {
        return if f > 0.0 {
            "Inf".to_string()
        } else {
            "-Inf".to_string()
        };
    }
    if f == 0.0 {
        return if f.is_sign_negative() {
            "-0".to_string()
        } else {
            "0".to_string()
        };
    }
    let abs_f = f.abs();
    let sign = if f < 0.0 { "-" } else { "" };

    // For numbers that are naturally expressible without scientific notation
    // (the half-open magnitude window [1e-4, 1e16)), use fixed-point
    // representation. For others, use scientific notation — matching `Num.Str`,
    // so `1e16` prints `1e+16` while `1e15` stays `1000000000000000`.
    if (1e-4..1e16).contains(&abs_f) {
        // Find shortest fixed-point round-trip representation
        for prec in 0..=20 {
            let candidate = format!("{sign}{abs_f:.prec$}");
            if let Ok(parsed) = candidate.parse::<f64>()
                && parsed == f
            {
                // Trim trailing zeros after decimal point, but keep at least the integer
                if candidate.contains('.') {
                    let trimmed = candidate.trim_end_matches('0').trim_end_matches('.');
                    return trimmed.to_string();
                }
                return candidate;
            }
        }
    }

    // Use scientific notation for very large/small numbers
    // Find shortest round-trip in scientific notation
    for prec in 0..=17 {
        let candidate = format!("{:.prec$e}", abs_f);
        if let Ok(parsed) = candidate.parse::<f64>()
            && parsed == abs_f
        {
            // Clean up: trim trailing zeros in mantissa
            let e_pos = candidate.find('e').unwrap();
            let mantissa = &candidate[..e_pos];
            let exp_str = &candidate[e_pos + 1..];
            let mantissa = if mantissa.contains('.') {
                mantissa.trim_end_matches('0').trim_end_matches('.')
            } else {
                mantissa
            };
            // Raku always writes the exponent with an explicit sign and a
            // 2-digit minimum (`1e-05`, `1e+20`, `1e-100`), matching `Num.Str`.
            let exp_num: i32 = exp_str.parse().unwrap_or(0);
            let exp_fmt = if exp_num < 0 {
                format!("-{:02}", exp_num.unsigned_abs())
            } else {
                format!("+{:02}", exp_num)
            };
            return format!("{sign}{mantissa}e{exp_fmt}");
        }
    }

    // Fallback: full precision
    format!("{}", f)
}
