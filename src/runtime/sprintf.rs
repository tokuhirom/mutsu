use crate::value::{Value, ValueView};
use crate::grapheme_break::UnicodeSegmentation;
use num_bigint::BigInt;

use super::sprintf_helpers::{
    apply_float_minus_zero, apply_width, format_float_fixed, format_g, format_inf_nan,
    format_rat_fixed, format_rat_sci, normalize_sci_exponent, sign_prefix,
};
use super::sprintf_floats_6e::{ExactNumber, render as render_6e_float};
use super::sprintf_hexfloat::format_hexfloat;
pub(crate) use super::sprintf_coerce::formats_natively;
use super::sprintf_validate::take_star_index;
pub(crate) use super::sprintf_validate::{
    directives_count_message, sprintf_arg_specs, sprintf_directive_count,
    sprintf_names_arguments, sprintf_sequential_count,
    validate_sprintf_arg_types, validate_sprintf_call, validate_sprintf_directives,
};

/// Numify a string argument the way Raku does when a numeric directive (%d,
/// %x, %f, ...) is given a string: this honours radix prefixes (0x/0o/0b),
/// underscores and rationals, so sprintf("%d", "0x1F") is 31, not 0.
fn sprintf_numify_str(s: &str) -> Option<Value> {
    super::str_numeric::parse_raku_str_to_numeric(s.trim())
}

/// The count a `*` width or precision takes from its argument: the
/// argument's numeric value truncated to an integer, a `Str` numified the
/// way a numeric directive numifies it (`sprintf('%-*s', "2", ...)`, LogP6's
/// `%level{length=2}`, #21639). A value that is no number counts as 0.
// Cost: O(n), n = the length of a Str argument.
pub(crate) fn star_count(arg: Option<&Value>) -> i64 {
    let Some(arg) = arg else { return 0 };
    let numeric = if arg.is_str_value() {
        match sprintf_numify_str(&arg.to_string_value()) {
            Some(n) => n,
            None => return 0,
        }
    } else {
        arg.deref_container()
    };
    match numeric.view() {
        ValueView::Int(i) => i,
        _ => {
            let f = numeric.to_f64();
            if f.is_finite() { f.trunc() as i64 } else { 0 }
        }
    }
}

/// Whether the lexically-active language version is 6.e or later. Several
/// sprintf flag semantics changed in 6.e: the sign is emitted before the radix
/// prefix (`%#x` of -256 is `-0x100`, not `0x-100`), the `+`/space flags no
/// longer apply to radix conversions (`%b`/`%o`/`%x`), `#` forces a trailing
/// decimal point on `%e`/`%f` even at precision 0, and the `0` flag zero-pads
/// strings. The version is read the same way `$*RAKU.version` is (the parser
/// global reflects the active `use vX` pragma).
// Cost: O(1).
pub(super) fn v6e_active() -> bool {
    let version = crate::parser::current_language_version();
    match version.strip_prefix("6.").and_then(|s| s.chars().next()) {
        Some(letter) => letter >= 'e',
        None => false,
    }
}

pub(crate) fn format_sprintf(fmt: &str, arg: Option<&Value>) -> String {
    match arg {
        Some(value) => format_sprintf_impl(fmt, std::slice::from_ref(value), false),
        None => format_sprintf_impl(fmt, &[], false),
    }
}

pub(crate) fn format_sprintf_args(fmt: &str, args: &[Value]) -> String {
    format_sprintf_impl(fmt, args, false)
}

pub(crate) fn format_zprintf_args(fmt: &str, args: &[Value]) -> String {
    format_sprintf_impl(fmt, args, true)
}

// Cost: O(f + sum of rendered argument lengths), f = bytes of the format.
fn format_sprintf_impl(fmt: &str, args: &[Value], z_mode: bool) -> String {
    let bytes = fmt.as_bytes();
    let len = bytes.len();
    let mut out = String::new();
    let mut pos = 0usize;
    let mut arg_index = 0usize;
    let v6e = v6e_active();
    while pos < len {
        if bytes[pos] != b'%' {
            // Literal text is UTF-8. Copy through to the next ASCII `%` (which
            // cannot sit inside a multi-byte sequence) so glyphs such as √/≈/π
            // survive, rather than each byte becoming a Latin-1 codepoint.
            let start = pos;
            while pos < len && bytes[pos] != b'%' {
                pos += 1;
            }
            out.push_str(&fmt[start..pos]);
            continue;
        }
        pos += 1; // skip '%'
        if pos < len && bytes[pos] == b'%' {
            out.push('%');
            pos += 1;
            continue;
        }
        // Check for positional argument specifier: N$ (digits followed by '$')
        let mut positional_arg: Option<usize> = None;
        {
            let start = pos;
            while pos < len && bytes[pos].is_ascii_digit() {
                pos += 1;
            }
            if pos > start && pos < len && bytes[pos] == b'$' {
                let n: usize = fmt[start..pos].parse().unwrap_or(1);
                positional_arg = Some(n.wrapping_sub(1)); // convert 1-based to 0-based
                pos += 1; // skip '$'
            } else {
                pos = start; // reset, not a positional specifier
            }
        }
        // Parse flags
        let mut flags = String::new();
        while pos < len {
            let b = bytes[pos];
            if b == b'-' || b == b'+' || b == b' ' || b == b'#' || b == b'0' {
                flags.push(b as char);
                pos += 1;
            } else {
                break;
            }
        }
        // Parse width
        let mut width = String::new();
        if pos < len && bytes[pos] == b'*' {
            pos += 1;
            let at = take_star_index(bytes, &mut pos, v6e).unwrap_or_else(|| {
                arg_index += 1;
                arg_index - 1
            });
            let w = star_count(args.get(at));
            // A negative `*` width left-justifies, as in C and rakudo.
            if w < 0 && !flags.contains('-') {
                flags.push('-');
            }
            width = w.unsigned_abs().to_string();
        } else {
            while pos < len && bytes[pos].is_ascii_digit() {
                width.push(bytes[pos] as char);
                pos += 1;
            }
        }
        // Parse precision
        let mut precision = String::new();
        let mut has_precision = false;
        if pos < len && bytes[pos] == b'.' {
            pos += 1;
            has_precision = true;
            if pos < len && bytes[pos] == b'*' {
                pos += 1;
                // A negative `*` precision counts as none; a float directive
                // refuses it up front (`validate_sprintf_arg_types`).
                let at = take_star_index(bytes, &mut pos, v6e).unwrap_or_else(|| {
                    arg_index += 1;
                    arg_index - 1
                });
                let p = star_count(args.get(at));
                if p < 0 {
                    has_precision = false;
                } else {
                    precision = p.to_string();
                }
            } else {
                while pos < len && bytes[pos].is_ascii_digit() {
                    precision.push(bytes[pos] as char);
                    pos += 1;
                }
            }
        }
        let spec = if pos < len {
            // Directives are ASCII; consume a full scalar so a stray non-ASCII
            // after `%` cannot leave `pos` in the middle of a UTF-8 sequence.
            let s = fmt[pos..].chars().next().unwrap();
            pos += s.len_utf8();
            s
        } else {
            's'
        };
        let width_num = width.parse::<usize>().unwrap_or(0);
        // A `.` with no digits is no precision for a string or an integer.
        let no_digits = precision.is_empty()
            && matches!(spec, 's' | 'd' | 'i' | 'b' | 'B' | 'o' | 'x' | 'X');
        let prec_num = if has_precision && !no_digits {
            Some(precision.parse::<usize>().unwrap_or(0))
        } else {
            None
        };
        // In 6.e the `0` flag zero-pads strings even when a precision is given,
        // so precision no longer cancels the `0` flag for `%s`.
        let prec_cancels_zero = has_precision
            && (matches!(spec, 'b' | 'B' | 'd' | 'i' | 'o' | 'x' | 'X' | 'u')
                || (spec == 's' && !v6e));
        // 6.e: for float specs the `0` flag beats `-` (zero-pads instead of
        // left-aligning), dropping the 6.d `apply_float_minus_zero` quirk.
        let zero_beats_minus = v6e
            && matches!(spec, 'f' | 'F' | 'e' | 'E' | 'g' | 'G')
            && flags.contains('0')
            && flags.contains('-');
        let mut zero_pad =
            flags.contains('0') && (!flags.contains('-') || zero_beats_minus) && !prec_cancels_zero;
        let mut left_align = flags.contains('-') && !zero_beats_minus;
        let float_minus_zero = !v6e
            && matches!(spec, 'f' | 'F' | 'e' | 'E')
            && flags.contains('-')
            && flags.contains('0');
        let plus_sign = flags.contains('+');
        let space_flag = flags.contains(' ');
        let hash_flag = flags.contains('#');
        // Determine which argument to use
        let effective_arg_index = if let Some(pa) = positional_arg {
            pa
        } else if spec == '%' {
            args.len()
        } else {
            let idx = arg_index;
            arg_index += 1;
            idx
        };
        // An argument can still be a container: a hash slice (`%h<a b>`)
        // yields its elements' item containers, and `sprintf('%d', ...)`
        // formatted those as 0. Format the contained value.
        let _decont_storage: Value;
        let raw_arg = match args.get(effective_arg_index) {
            Some(v) if v.is_container_ref() || matches!(v.view(), ValueView::Scalar(_)) => {
                _decont_storage = v.deref_container().descalarize().clone();
                Some(&_decont_storage)
            }
            other => other,
        };
        let _mixin_storage: Value;
        // A Mixin formats as its inner value, and an `Int` subclass instance
        // as its `Int` payload (`builtins::native_base`).
        let arg = match raw_arg.map(Value::view) {
            Some(ValueView::Mixin(inner, _)) => {
                _mixin_storage = (**inner).clone();
                Some(&_mixin_storage)
            }
            Some(ValueView::Instance { .. }) => {
                match raw_arg.and_then(crate::builtins::native_base::numeric_subclass_payload)
                {
                    Some(payload) => {
                        _mixin_storage = payload;
                        Some(&_mixin_storage)
                    }
                    None => raw_arg,
                }
            }
            _ => raw_arg,
        };
        let int_val = || match arg.map(Value::view) {
            Some(ValueView::Int(i)) => i,
            Some(ValueView::BigInt(bi)) => num_traits::ToPrimitive::to_i64(bi.as_ref())
                .unwrap_or_else(|| {
                    if bi.sign() == num_bigint::Sign::Minus {
                        i64::MIN
                    } else {
                        i64::MAX
                    }
                }),
            Some(ValueView::Num(f)) => f as i64,
            Some(ValueView::Rat(n, d)) if d != 0 => n / d,
            Some(ValueView::FatRat(n, d)) if d != 0 => n / d,
            Some(ValueView::BigRat(n, d)) if d != &num_bigint::BigInt::from(0) => {
                use num_traits::ToPrimitive;
                (n / d).to_i64().unwrap_or(0)
            }
            Some(ValueView::Str(s)) => match sprintf_numify_str(&s).as_ref().map(Value::view) {
                Some(ValueView::Int(i)) => i,
                Some(ValueView::BigInt(bi)) => {
                    num_traits::ToPrimitive::to_i64(bi.as_ref()).unwrap_or(0)
                }
                Some(ValueView::Num(f)) => f as i64,
                Some(ValueView::Rat(n, d)) if d != 0 => n / d,
                _ => s
                    .trim()
                    .parse::<i64>()
                    .unwrap_or_else(|_| s.trim().parse::<f64>().unwrap_or(0.0) as i64),
            },
            Some(ValueView::Bool(true)) => 1,
            Some(ValueView::Bool(false)) => 0,
            _ => 0,
        };
        let bigint_val = || match arg.map(Value::view) {
            Some(ValueView::BigInt(bi)) => (**bi).clone(),
            Some(ValueView::Int(i)) => BigInt::from(i),
            Some(ValueView::Num(f)) => BigInt::from(f as i64),
            Some(ValueView::Rat(n, d)) if d != 0 => BigInt::from(n / d),
            Some(ValueView::FatRat(n, d)) if d != 0 => BigInt::from(n / d),
            Some(ValueView::BigRat(n, d)) if d != &num_bigint::BigInt::from(0) => n / d,
            Some(ValueView::Str(s)) => match sprintf_numify_str(&s).as_ref().map(Value::view) {
                Some(ValueView::BigInt(bi)) => (**bi).clone(),
                Some(ValueView::Int(i)) => BigInt::from(i),
                Some(ValueView::Num(f)) => BigInt::from(f as i64),
                Some(ValueView::Rat(n, d)) if d != 0 => BigInt::from(n / d),
                _ => s.trim().parse::<BigInt>().unwrap_or_else(|_| {
                    BigInt::from(s.trim().parse::<f64>().unwrap_or(0.0) as i64)
                }),
            },
            Some(ValueView::Bool(true)) => BigInt::from(1),
            Some(ValueView::Bool(false)) => BigInt::from(0),
            _ => BigInt::from(0),
        };
        let float_val = || match arg.map(Value::view) {
            Some(ValueView::Int(i)) => i as f64,
            Some(ValueView::Num(f)) => f,
            // The value of a `Set.fmt` pair.
            Some(ValueView::Bool(b)) => f64::from(u8::from(b)),
            Some(ValueView::Rat(n, d)) if d != 0 => crate::value::rat_to_f64(n, d),
            Some(ValueView::FatRat(n, d)) if d != 0 => crate::value::rat_to_f64(n, d),
            Some(ValueView::BigRat(n, d)) if d != &num_bigint::BigInt::from(0) => {
                use num_traits::ToPrimitive;
                let result = n * BigInt::from(1_000_000_000i64) / d;
                result.to_f64().unwrap_or(0.0) / 1_000_000_000.0
            }
            Some(ValueView::Str(s)) => match sprintf_numify_str(&s).as_ref().map(Value::view) {
                Some(ValueView::Int(i)) => i as f64,
                Some(ValueView::Num(f)) => f,
                Some(ValueView::Rat(n, d)) if d != 0 => crate::value::rat_to_f64(n, d),
                Some(ValueView::BigInt(bi)) => {
                    num_traits::ToPrimitive::to_f64(bi.as_ref()).unwrap_or(0.0)
                }
                _ => s.trim().parse::<f64>().unwrap_or(0.0),
            },
            _ => 0.0,
        };
        let rendered = match spec {
            // `%5%`: a percent sign in a field.
            '%' => "%".to_string(),
            's' => match arg {
                Some(v) => {
                    let s = v.to_string_value();
                    if let Some(p) = prec_num {
                        s.graphemes(true).take(p).collect()
                    } else {
                        s
                    }
                }
                _ => String::new(),
            },
            'd' | 'i' => {
                let i = bigint_val();
                let is_neg = i < BigInt::from(0);
                let prefix = sign_prefix(is_neg, plus_sign, space_flag);
                let mut abs = if is_neg {
                    format!("{}", -&i)
                } else {
                    format!("{}", i)
                };
                if let Some(p) = prec_num {
                    if p == 0 && abs == "0" {
                        abs.clear();
                    } else if abs.len() < p {
                        abs = format!("{:0>width$}", abs, width = p);
                    }
                }
                if abs.is_empty() && prefix.is_empty() {
                    String::new()
                } else {
                    format!("{}{}", prefix, abs)
                }
            }
            'u' => {
                let i = bigint_val();
                if i < BigInt::from(0) {
                    "0".to_string()
                } else {
                    i.to_str_radix(10)
                }
            }
            'x' | 'X' => {
                let i = bigint_val();
                let is_neg = i < BigInt::from(0);
                let is_zero = i == BigInt::from(0);
                let abs_val = if is_neg { -&i } else { i };
                let mut digits = abs_val.to_str_radix(16);
                if spec == 'X' {
                    digits = digits.to_uppercase();
                }
                if let Some(p) = prec_num {
                    if p == 0 && digits == "0" {
                        digits.clear();
                    } else if digits.len() < p {
                        digits = format!("{:0>width$}", digits, width = p);
                    }
                }
                if digits.is_empty() {
                    String::new()
                } else {
                    let neg_sign = if is_neg { "-" } else { "" };
                    let hash_prefix = if hash_flag && !is_zero {
                        if spec == 'X' { "0X" } else { "0x" }
                    } else {
                        ""
                    };
                    if v6e {
                        // 6.e: sign precedes the radix prefix (`-0x100`).
                        format!("{}{}{}", neg_sign, hash_prefix, digits)
                    } else {
                        format!("{}{}{}", hash_prefix, neg_sign, digits)
                    }
                }
            }
            'o' => {
                let i = bigint_val();
                let is_neg = i < BigInt::from(0);
                let is_zero = i == BigInt::from(0);
                let abs_val = if is_neg { -&i } else { i };
                let mut digits = abs_val.to_str_radix(8);
                if let Some(p) = prec_num {
                    if p == 0 && digits == "0" {
                        digits.clear();
                    } else if digits.len() < p {
                        digits = format!("{:0>width$}", digits, width = p);
                    }
                }
                if digits.is_empty() {
                    String::new()
                } else {
                    let neg_sign = if is_neg { "-" } else { "" };
                    if v6e {
                        // 6.e: sign precedes the `0` prefix (`-0400`).
                        let prefix = if hash_flag && !is_zero && !digits.starts_with('0') {
                            "0"
                        } else {
                            ""
                        };
                        format!("{}{}{}", neg_sign, prefix, digits)
                    } else if hash_flag && !is_zero {
                        if is_neg {
                            format!("0{}{}", neg_sign, digits)
                        } else if !digits.starts_with('0') {
                            format!("0{}", digits)
                        } else {
                            digits
                        }
                    } else {
                        format!("{}{}", neg_sign, digits)
                    }
                }
            }
            'b' | 'B' => {
                let i = bigint_val();
                let is_neg = i < BigInt::from(0);
                let is_zero = i == BigInt::from(0);
                // 6.e: the `+`/space flags do not apply to radix conversions.
                let sign = if v6e {
                    if is_neg { "-" } else { "" }
                } else {
                    sign_prefix(is_neg, plus_sign, space_flag)
                };
                let abs_val = if is_neg { -&i } else { i };
                let mut digits = abs_val.to_str_radix(2);
                if let Some(p) = prec_num {
                    if p == 0 && digits == "0" {
                        digits.clear();
                    } else if digits.len() < p {
                        digits = format!("{:0>width$}", digits, width = p);
                    }
                }
                if digits.is_empty() {
                    String::new()
                } else {
                    let hash_prefix = if hash_flag && !is_zero {
                        if spec == 'B' { "0B" } else { "0b" }
                    } else {
                        ""
                    };
                    format!("{}{}{}", sign, hash_prefix, digits)
                }
            }
            // `zprintf`'s `%g` is a form of its own.
            'e' | 'E' | 'f' | 'F' | 'g' | 'G' if v6e && !(z_mode && matches!(spec, 'g' | 'G')) => {
                let exact = arg.and_then(ExactNumber::of_exact_value);
                match exact.or_else(|| ExactNumber::of_num(float_val())) {
                    Some(number) => {
                        let prefix = sign_prefix(number.negative, plus_sign, space_flag);
                        let digits = render_6e_float(&number, spec, prec_num, hash_flag);
                        format!("{prefix}{digits}")
                    }
                    None => {
                        // A zero fill is for digits.
                        zero_pad = false;
                        left_align = flags.contains('-');
                        let mut rendered = format_inf_nan(float_val(), plus_sign, space_flag);
                        // `%E` keeps `Inf`.
                        if matches!(spec, 'F' | 'G') {
                            rendered.make_ascii_uppercase();
                        }
                        rendered
                    }
                }
            }
            'f' | 'F' => {
                let p = prec_num.unwrap_or(6);
                // Use exact rational formatting (round-half-away-from-zero, like
                // Rakudo) for all numeric args; fall back to float only for
                // non-numeric arguments.
                format_rat_fixed(arg, p, plus_sign, space_flag)
                    .unwrap_or_else(|| format_float_fixed(float_val(), p, plus_sign, space_flag))
            }
            'e' | 'E' => {
                let p = prec_num.unwrap_or(6);
                // Use exact rational formatting (exponent from the original
                // value, mantissa rounded half-away-from-zero and NOT re-
                // normalized on carry) for numeric args, matching Rakudo; fall
                // back to float only for non-numeric arguments and inf/nan.
                if let Some(rendered) =
                    format_rat_sci(arg, p, plus_sign, space_flag, spec == 'E')
                {
                    rendered
                } else {
                    let f = float_val();
                    if f.is_infinite() || f.is_nan() {
                        format_inf_nan(f, plus_sign, space_flag)
                    } else {
                        let is_neg = f.is_sign_negative() && (f != 0.0 || f.is_sign_negative());
                        let prefix = sign_prefix(is_neg, plus_sign, space_flag);
                        let abs = f.abs();
                        let formatted = if spec == 'e' {
                            normalize_sci_exponent(&format!("{:.*e}", p, abs))
                        } else {
                            normalize_sci_exponent(&format!("{:.*E}", p, abs))
                        };
                        format!("{}{}", prefix, formatted)
                    }
                }
            }
            'g' | 'G' => {
                let f = float_val();
                if f.is_infinite() || f.is_nan() {
                    let rendered = format_inf_nan(f, plus_sign, space_flag);
                    // 6.e: `%G` uppercases the special values (`INF`/`NAN`);
                    // 6.d and earlier render them in `Inf`/`NaN` casing like `%g`.
                    if v6e && spec == 'G' {
                        rendered.to_ascii_uppercase()
                    } else {
                        rendered
                    }
                } else if z_mode {
                    // zprintf %g/%G: precision means decimal places (like %f),
                    // uses e/E notation for large/small numbers.
                    // Switching threshold matches standard %g: exp < -4 or exp >= prec.
                    let p = prec_num.unwrap_or(6);
                    let is_neg = f.is_sign_negative() && (f != 0.0 || f.is_sign_negative());
                    let prefix = sign_prefix(is_neg, plus_sign, space_flag);
                    let abs = f.abs();
                    let exp = if abs == 0.0 {
                        0i32
                    } else {
                        abs.log10().floor() as i32
                    };
                    let use_sci = exp < -4 || exp >= p.max(1) as i32;
                    if use_sci {
                        // Scientific notation: format mantissa with p decimal places
                        let mantissa = abs / 10f64.powi(exp);
                        let formatted_mantissa = format!("{:.*}", p, mantissa);
                        let exp_sign = if exp >= 0 { '+' } else { '-' };
                        let exp_digits = format!("{:02}", exp.unsigned_abs());
                        // zprintf's round-trippable form uses the format letter
                        // (`g`/`G`) as the exponent separator. But once the field
                        // is wider than the natural output (so width padding
                        // applies), raku falls back to the standard `e`/`E`
                        // separator. Decide by comparing the natural length.
                        let natural_len = prefix.len()
                            + formatted_mantissa.len()
                            + 1 // exponent char
                            + 1 // exponent sign
                            + exp_digits.len();
                        let e_char = if width_num > natural_len {
                            if spec == 'G' { 'E' } else { 'e' }
                        } else if spec == 'G' {
                            'G'
                        } else {
                            'g'
                        };
                        format!(
                            "{}{}{}{}{}",
                            prefix, formatted_mantissa, e_char, exp_sign, exp_digits
                        )
                    } else {
                        // Fixed notation: p decimal places, then strip trailing
                        // zeros (and a bare trailing decimal point) like standard
                        // `%g` — so 0 renders as "0", not "0.000000". The `#`
                        // (alternate) flag keeps the trailing zeros.
                        let mut body = format!("{:.*}", p, abs);
                        if !hash_flag && body.contains('.') {
                            body.truncate(body.trim_end_matches('0').trim_end_matches('.').len());
                        }
                        format!("{prefix}{body}")
                    }
                } else {
                    let is_neg = f.is_sign_negative() && (f != 0.0 || f.is_sign_negative());
                    let prefix = sign_prefix(is_neg, plus_sign, space_flag);
                    let abs = f.abs();
                    let p = prec_num.unwrap_or(6).max(1);
                    let formatted = format_g(abs, p, spec == 'G', hash_flag);
                    format!("{}{}", prefix, formatted)
                }
            }
            'a' | 'A' => {
                // C99 hexadecimal float. The rendering is of the f64 itself, so
                // a Rat argument is first converted to the double it denotes
                // (`sprintf("%a", 27.1)` is the hexfloat of 27.1e0).
                format_hexfloat(
                    float_val(),
                    prec_num,
                    plus_sign,
                    space_flag,
                    hash_flag,
                    spec == 'A',
                )
            }
            'c' => {
                let i = int_val();
                char::from_u32(i as u32).unwrap_or('\0').to_string()
            }
            _ => match arg {
                Some(v) => v.to_string_value(),
                None => String::new(),
            },
        };
        // 6.e: `NaN` takes no sign.
        let rendered = match rendered.strip_prefix(['+', ' ']) {
            Some(number) if v6e && number.eq_ignore_ascii_case("nan") && spec != 's' => {
                number.to_string()
            }
            _ => rendered,
        };
        // 6.d zero-pads o/x/X by prepending zeros before the whole (sign-first)
        // body. 6.e instead threads the sign/prefix out (handled by
        // `zero_pad_prefix_len`), so o/x/X drop out of `plain_zero`. A string
        // has no sign, so its zeros always come first.
        let plain_zero = (matches!(spec, 'o' | 'x' | 'X') && !v6e) || spec == 's';
        if float_minus_zero && width_num > 0 {
            apply_float_minus_zero(&mut out, &rendered, width_num);
        } else {
            apply_width(
                &mut out, &rendered, width_num, left_align, zero_pad, plain_zero,
            );
        }
    }
    out
}
