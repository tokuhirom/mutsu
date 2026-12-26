use super::super::parse_result::{PError, PResult, parse_char, parse_tag};

use crate::ast::Expr;

mod literal_value;
pub use literal_value::{decimal_literal_value, numeric_literal_value};

fn decimal_digit_value(c: char) -> Option<u32> {
    crate::ucd::numeric::unicode_decimal_digit_value(c)
}

/// Recognize the imaginary-number literal suffix after a numeral: bare `i`
/// (`4i`) or the backslash-escaped `\i` (`4\i`). The backslash form is Raku's
/// generic "don't continue scanning the previous token" disambiguator; unlike
/// the dotted `.i` method-call syntax, both forms are the postfix *operator*
/// (`&postfix:<i>`), not a real dispatchable method — `4.i` correctly throws
/// X::Method::NotFound. Returns the remaining input after the suffix.
/// The imaginary literal `<number>i` the parser folds to its Complex value,
/// remembering the number as written (`text`, underscores removed): RakuAST
/// keeps it under a `Postfix("i")` as the literal it is (`0.0i` a
/// `RatLiteral`, `3e2i` a `NumLiteral`).
// Cost: O(t), t = length of the text.
fn imaginary(text: &str, im: f64) -> Expr {
    Expr::spelled(Expr::Literal(crate::ast::Literal::complex(0.0, im)), || {
        crate::ast::spelled::Spelling::Imaginary(text.into())
    })
}

pub(super) fn is_superscript_digit(c: char) -> bool {
    matches!(
        c,
        '\u{2070}' | '\u{00B9}' | '\u{00B2}' | '\u{00B3}' | '\u{2074}'..='\u{2079}'
    )
}

fn strip_imaginary_suffix(rest: &str) -> Option<&str> {
    let after = rest
        .strip_prefix('i')
        .or_else(|| rest.strip_prefix("\\i"))?;
    if after.starts_with(|c: char| c.is_alphanumeric() || c == '_') {
        None
    } else {
        Some(after)
    }
}

/// Build a fatal parse error with X::Str::Numeric exception for a radix body
/// whose character `pos` is no digit of `base`.
fn make_radix_digit_error(base: u32, body: &str, pos: usize) -> PError {
    let indicator = crate::numeral::build_source_indicator(body, pos);
    let message =
        format!("Cannot convert string to number: malformed base-{base} number {indicator}");
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert("pos", crate::ast::compile_error::ErrAttr::int(pos as i64));
    for (name, text) in [
        ("message", message.clone()),
        ("source", body.to_string()),
        ("reason", format!("malformed base-{base} number")),
        ("source-indicator", indicator),
    ] {
        attrs.insert(name, crate::ast::compile_error::ErrAttr::str(text));
    }
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Str::Numeric"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// The `X::Syntax::Malformed` of a `:16<...>` whose body is no radix number at
/// all: `:16<>`, `:16<1__0>`, `:16<-ff>`.
fn malformed_radix_number() -> PError {
    let message = "Malformed radix number".to_string();
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "what",
        crate::ast::compile_error::ErrAttr::str("radix number".to_string()),
    );
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Malformed"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// Whether `digits` is what the grammar takes between the brackets of a radix
/// number before it looks at the radix: runs of letters and digits with single
/// underscores between them, and at most one point.
// Cost: O(n), n = length of `digits`.
fn is_radix_body(digits: &str) -> bool {
    let run = |part: &str| {
        !part.is_empty()
            && part.split('_').all(|word| {
                !word.is_empty()
                    && word
                        .chars()
                        .all(|c| crate::numeral::digit_value(c).is_some())
            })
    };
    match digits.split_once('.') {
        Some((whole, fraction)) => (whole.is_empty() || run(whole)) && run(fraction),
        None => run(digits),
    }
}

/// Build a fatal parse error with X::Syntax::Confused exception.
fn make_confused_error(reason: &str) -> PError {
    let message = format!("Confused: {}", reason);
    let mut attrs = crate::ast::compile_error::ErrAttrs::new();
    attrs.insert(
        "message",
        crate::ast::compile_error::ErrAttr::str(message.clone()),
    );
    attrs.insert(
        "reason",
        crate::ast::compile_error::ErrAttr::str(reason.to_string()),
    );
    let exception = crate::ast::compile_error::CompileError::make_instance(
        crate::symbol::Symbol::intern("X::Syntax::Confused"),
        attrs,
    );
    PError::fatal_with_exception(message, Box::new(exception))
}

/// Rakudo's worry about `literal`, a decimal number that starts with a 0 as an
/// octal one of C does; `rest` is the text after it.
// Cost: O(l), l = length of the line.
fn worry_leading_zero(literal: &str, rest: &str) {
    if crate::parser::stmt::simple::worries_suppressed() {
        return;
    }
    let digits = match literal.trim_start_matches('0') {
        "" => "0",
        digits => digits,
    };
    let octal = if digits.contains(['8', '9']) {
        format!("'0o' prefix, but note that {digits} is not a valid octal number")
    } else {
        format!("'0o' prefix; like, '0o{digits}'")
    };
    let message = format!(
        "Leading 0 has no meaning. If you meant to create an octal number, use {octal}. \
         If you meant to create a string, please add quotation marks."
    );
    let at = crate::parser::primary::source_span(rest, rest).from;
    crate::parser::add_parse_worry(
        crate::word_wrap::naive_word_wrap(&message, 72).replace('\n', "\n    "),
        super::current_line_number(literal),
        crate::parser::primary::span_text::here_pointer(at),
    );
}

/// rakudo's sorrow for `0b12`: `digits` has one that the radix does not have.
// Cost: O(n), n = length of `digits`.
fn invalid_number_error(digits: &str) -> PError {
    PError::comp_adhoc(format!("'{digits}' is not a valid number"))
}

/// rakudo's sorrow for `1__0` and `0x1__0`.
fn multi_underscore_error() -> PError {
    const COMPLAINT: &str = "Only isolated underscores are allowed inside numbers";
    let sorrow = crate::ast::compile_error::CompileError::make_exception(
        "X::Comp::AdHoc",
        &[
            (
                "message",
                crate::ast::compile_error::ErrAttr::str(COMPLAINT.to_string()),
            ),
            (
                "payload",
                crate::ast::compile_error::ErrAttr::str(COMPLAINT.to_string()),
            ),
        ],
    );
    PError::comp_group(sorrow, false, "Confused", COMPLAINT.to_string())
}

/// `1__0`: a run of two or more underscores *between digits*. A single
/// underscore between digits is a legal separator, so `scan_decimal_digits`
/// simply stops before an invalid one and lets the statement parse fail with a
/// generic "Confused" — which told the reader nothing. rakudo diagnoses this
/// precisely ("Only isolated underscores are allowed inside numbers") as a
/// *sorrow* and then panics on the leftover, so what it throws is an
/// `X::Comp::Group` (roast/S02-literals/underscores.t).
///
/// Deliberately narrow: the run must be digit-delimited on both sides. A
/// trailing `10_` or a leading `_10` is a different (and differently-typed)
/// error in rakudo — `X::Syntax::Confused` and `X::Undeclared::Symbols` — and
/// both are already right, so this must not claim them.
fn check_multi_underscore(input: &str) -> Result<(), PError> {
    let bytes = input.as_bytes();
    let mut i = 0;
    let mut saw_digit = false;
    while i < bytes.len() {
        let c = bytes[i];
        if c.is_ascii_digit() {
            saw_digit = true;
            i += 1;
            continue;
        }
        if c != b'_' {
            break;
        }
        let run_start = i;
        while i < bytes.len() && bytes[i] == b'_' {
            i += 1;
        }
        let run_len = i - run_start;
        let followed_by_digit = bytes.get(i).is_some_and(u8::is_ascii_digit);
        if run_len >= 2 && saw_digit && followed_by_digit {
            return Err(multi_underscore_error().or_at(&input[run_start..]));
        }
        if !followed_by_digit {
            break;
        }
    }
    Ok(())
}

/// Refuse a word operator or statement modifier glued to the end of a number
/// (`1x 4`, `0x⒋`, `1if $c`): a number ends where no word goes on, so rakudo
/// reads neither (`Confused`). A postfix the program declared (`5min`) is fine,
/// and so is a word after a literal that ends in no digit (`½x 4`,
/// `:16<FF>x 2`). `literal` is the number as written.
// Cost: O(w), w = length of the word after the number.
pub(super) fn refuse_glued_word(literal: &str, rest: &str) -> Result<(), PError> {
    if !rest.starts_with(|c: char| c.is_ascii_alphabetic())
        || !literal.ends_with(|c: char| c.is_ascii_alphabetic() || decimal_digit_value(c).is_some())
    {
        return Ok(());
    }
    let end = rest
        .find(|c: char| {
            // A letter number (`ↂ`) is no letter of a name: `1xↂ` is `x` too.
            let letter = c.is_alphabetic() && !c.is_numeric();
            !(letter || c.is_ascii_digit() || c == '_')
        })
        .unwrap_or(rest.len());
    let word = &rest[..end];
    let modifier = matches!(
        word,
        "if" | "unless" | "with" | "without" | "for" | "while" | "until" | "given" | "when"
    );
    let infix =
        |op: &str| crate::core_infix_names::rakudo_declares_infix(op) || matches!(op, "ff" | "fff");
    // `3R- 4`, `3Rx 4`: a reversed operator is one word with its `R`.
    let reversed = rest.strip_prefix('R').is_some_and(|op| {
        infix(&word[1..]) || crate::core_infix_names::longest_core_symbolic_infix(op).is_some()
    });
    if (modifier || reversed || infix(word))
        && crate::parser::stmt::simple::match_user_declared_postfix_op(rest).is_none()
    {
        return Err(make_confused_error("a word glued to a number"));
    }
    Ok(())
}

fn hex_alpha_value(c: char) -> Option<u32> {
    match c {
        'a'..='f' => Some(10 + (c as u32 - 'a' as u32)),
        'A'..='F' => Some(10 + (c as u32 - 'A' as u32)),
        'ａ'..='ｆ' => Some(10 + (c as u32 - 'ａ' as u32)),
        'Ａ'..='Ｆ' => Some(10 + (c as u32 - 'Ａ' as u32)),
        _ => None,
    }
}

fn starts_with_decimal_digit(input: &str) -> bool {
    input.chars().next().and_then(decimal_digit_value).is_some()
}

fn scan_decimal_digits(input: &str) -> Option<(&str, String)> {
    // Per Raku spec, a single underscore is allowed only between two digits
    // within a numeric literal. Underscores cannot appear at the start, end,
    // or adjacent to non-digit positions, and consecutive underscores are
    // disallowed.
    let mut end = 0;
    let mut clean = String::new();
    let mut saw_digit = false;
    let mut last_end_before_underscore: Option<usize> = None;
    let mut chars = input.char_indices().peekable();
    while let Some((i, c)) = chars.next() {
        if c == '_' {
            // Underscore is only valid if the previous char was a digit and
            // the next char is also a digit. Otherwise stop here and roll
            // back to before the underscore.
            if !saw_digit {
                break;
            }
            // Peek at next char.
            let next_is_digit = chars
                .peek()
                .map(|(_, nc)| decimal_digit_value(*nc).is_some())
                .unwrap_or(false);
            if !next_is_digit {
                // Don't consume this underscore; stop scanning.
                last_end_before_underscore = Some(i);
                break;
            }
            end = i + c.len_utf8();
            continue;
        }
        if let Some(dv) = decimal_digit_value(c) {
            clean.push(char::from_digit(dv, 10).unwrap());
            saw_digit = true;
            end = i + c.len_utf8();
            continue;
        }
        break;
    }
    if saw_digit {
        let stop = last_end_before_underscore.unwrap_or(end);
        Some((&input[stop..], clean))
    } else {
        None
    }
}

fn parse_prefixed_radix<'a>(
    input: &'a str,
    lower_prefix: &'static str,
    upper_prefix: &'static str,
    radix: u32,
    digit_value: impl Fn(char) -> Option<u32>,
) -> Option<PResult<'a, Expr>> {
    let (rest, _) = if let Ok((r, _)) = parse_tag(input, lower_prefix) {
        (r, ())
    } else if let Ok((r, _)) = parse_tag(input, upper_prefix) {
        (r, ())
    } else {
        return None;
    };
    let mut end = 0;
    let mut clean = String::new();
    for c in rest.chars() {
        // One underscore may stand after the prefix and between two digits.
        if c == '_' {
            let is_digit = |text: &str| {
                let first = text.chars().next();
                first.and_then(&digit_value).is_some_and(|v| v < radix)
            };
            let after = &rest[end + 1..];
            if is_digit(after) {
                end += 1;
                continue;
            }
            if !clean.is_empty() && is_digit(after.trim_start_matches('_')) {
                return Some(Err(multi_underscore_error()));
            }
            break;
        }
        if let Some(v) = digit_value(c) {
            if v < radix {
                clean.push(char::from_digit(v, 36).unwrap());
                end += c.len_utf8();
                continue;
            }
            break;
        }
        break;
    }
    if clean.is_empty() && rest.starts_with(|c: char| c.is_ascii_digit()) {
        let digits = rest
            .find(|c: char| !c.is_ascii_digit() && c != '_')
            .map_or(rest, |n| &rest[..n]);
        return Some(Err(
            invalid_number_error(digits).or_at(&rest[digits.len()..])
        ));
    }
    // No digit after the prefix: it was not a radix literal at all, but the
    // integer `0` with what follows it (`0dB` is `0` and a user
    // `postfix:<dB>`), as rakudo's grammar backtracks to a plain integer.
    if clean.is_empty() {
        return None;
    }
    // A vulgar fraction (`0xF½`) and a superscript power (`0xF²`) are postfixes
    // of the number; any other Unicode numeral is no digit of this radix.
    let remaining = &rest[end..];
    // `0b12`, `0o8`: a digit the radix does not have.
    if remaining.starts_with(|c: char| c.is_ascii_digit()) {
        let digits = rest
            .find(|c: char| !c.is_ascii_digit() && c != '_')
            .map_or(rest, |n| &rest[..n]);
        let after = &rest[digits.len()..];
        return Some(Err(invalid_number_error(digits).or_at(after)));
    }
    if let Some(next_ch) = remaining.chars().next()
        && next_ch.is_numeric()
        && !next_ch.is_ascii_digit()
        && !is_superscript_digit(next_ch)
        && crate::ucd::numeric::unicode_rat_value(next_ch).is_none()
    {
        return Some(Err(PError::expected(
            "confused by Unicode numeric character after radix literal",
        )));
    }
    // Reject ambiguous forms like 0b1.1e10 (binary with decimal-like exponent)
    if let Some(after_dot) = remaining.strip_prefix('.') {
        // Check if it looks like a decimal fraction followed by exponent
        let has_digits = after_dot.chars().next().is_some_and(|c| c.is_ascii_digit());
        if has_digits {
            let digit_end_offset = after_dot
                .char_indices()
                .take_while(|(_, c)| c.is_ascii_digit() || *c == '_')
                .last()
                .map(|(i, c)| i + c.len_utf8())
                .unwrap_or(0);
            let after_frac = &after_dot[digit_end_offset..];
            if digit_end_offset > 0 && (after_frac.starts_with('e') || after_frac.starts_with('E'))
            {
                let msg = "Ambiguous use of radix prefix with fractional exponent".to_string();
                let mut attrs = crate::ast::compile_error::ErrAttrs::new();
                attrs.insert(
                    "what",
                    crate::ast::compile_error::ErrAttr::str("postfix".to_string()),
                );
                attrs.insert(
                    "message",
                    crate::ast::compile_error::ErrAttr::str(msg.clone()),
                );
                let exception = crate::ast::compile_error::CompileError::make_instance(
                    crate::symbol::Symbol::intern("X::Syntax::Malformed"),
                    attrs,
                );
                return Some(Err(PError::fatal_with_exception(msg, Box::new(exception))));
            }
        }
    }
    Some(Ok((remaining, parse_int_radix(&clean, radix))))
}

/// Wrap a bare numeric-literal statement expression in `Expr::LiteralSrc` when
/// the `source` the user wrote differs from the canonical stringification of the
/// parsed value — e.g. `0xFF`/`0b1010` (radix), `6.02e23` (scientific), or `∞`
/// (Unicode infinity). The sink-context "Useless use of ..." warning then echoes
/// the original format instead of the rounded/decimal value.
///
/// This is applied ONLY at the bare-expression-statement level (the sink-warn
/// position), never inside the primary parser — so a `LiteralSrc` never leaks
/// into signatures, type-checked assignments, ranges, etc., where downstream
/// passes pattern-match a plain `Expr::Literal`. Only `Int`/`BigInt`/`Num`
/// literals are wrapped; everything else passes through untouched.
pub fn wrap_divergent_literal(expr: Expr, source: &str) -> Expr {
    if let Expr::Literal(v) = &expr
        && matches!(
            v.view(),
            crate::ast::LitView::Int(_)
                | crate::ast::LitView::BigInt(_)
                | crate::ast::LitView::Num(_)
        )
    {
        let trimmed = source.trim();
        // Only preserve the format of a *bare* literal token. A parenthesized
        // or otherwise composite source (`(1)`, `(0xFF)`) must NOT be wrapped:
        // its consumed span includes grouping syntax that is not part of the
        // literal, and wrapping it would (a) echo the parens in the sink
        // warning and (b) hide the plain `Expr::Literal` from the "two terms in
        // a row" / "block in infix position" parse-error checks that follow.
        // A numeric literal token never contains parentheses or inner
        // whitespace, so reject any source that does.
        let is_clean_token = !trimmed.is_empty()
            && !trimmed
                .chars()
                .any(|c| c == '(' || c == ')' || c.is_whitespace());
        if is_clean_token && trimmed != v.to_string_value() {
            return Expr::LiteralSrc(v.clone(), trimmed.into());
        }
    }
    expr
}

/// Parse an integer string with given radix, using BigInt for overflow.
pub(super) fn parse_int_radix(clean: &str, radix: u32) -> Expr {
    if let Ok(n) = i64::from_str_radix(clean, radix) {
        Expr::Literal(crate::ast::Literal::int(n))
    } else if let Some(n) = num_bigint::BigInt::parse_bytes(clean.as_bytes(), radix) {
        Expr::Literal(crate::ast::Literal::bigint(n))
    } else {
        Expr::Literal(crate::ast::Literal::int(0))
    }
}

/// Parse an integer literal (including underscore separators).
pub(super) fn integer(input: &str) -> PResult<'_, Expr> {
    integer_impl(input, true)
}

/// Like `integer`, but never emits the "Leading 0 does not indicate octal"
/// warning. Used when parsing a `<...>` quote-word: `<021>` becomes an
/// allomorphic IntStr whose Int value ignores the leading zero (decimal 21),
/// but the word is a string literal, not numeric-literal syntax, so the
/// octal-typo warning must not fire.
pub(super) fn integer_no_warn(input: &str) -> PResult<'_, Expr> {
    integer_impl(input, false)
}

fn integer_impl(input: &str, warn: bool) -> PResult<'_, Expr> {
    if let Some(plain) = super::plain_number::plain_literal(input) {
        return Ok(plain);
    }
    check_multi_underscore(input)?;
    // Hex: 0x...
    if let Some(result) = parse_prefixed_radix(input, "0x", "0X", 16, |c| {
        decimal_digit_value(c).or_else(|| hex_alpha_value(c))
    }) {
        return result;
    }
    // Octal: 0o...
    if let Some(result) = parse_prefixed_radix(input, "0o", "0O", 8, decimal_digit_value) {
        return result;
    }
    // Binary: 0b...
    if let Some(result) = parse_prefixed_radix(input, "0b", "0B", 2, decimal_digit_value) {
        return result;
    }
    // Decimal: 0d...
    if let Some(result) = parse_prefixed_radix(input, "0d", "0D", 10, decimal_digit_value) {
        return result;
    }
    let (rest, clean) = scan_decimal_digits(input).ok_or_else(|| PError::expected("digits"))?;
    // Don't consume if next char is '.' followed by digit (that's a decimal)
    if let Some(after_dot) = rest.strip_prefix('.')
        && starts_with_decimal_digit(after_dot)
    {
        return Err(PError::expected("integer (not decimal)"));
    }
    // `0_7` and `01e3` draw no worry.
    if warn && input.starts_with('0') && clean.len() > 1 && !rest.starts_with(['e', 'E']) {
        let literal = &input[..input.len() - rest.len()];
        if !literal.contains('_') {
            worry_leading_zero(literal, rest);
        }
    }
    // Check for scientific notation on integer: 42e0 → Num(42.0)
    if rest.starts_with('e') || rest.starts_with('E') {
        let mut r = &rest[1..];
        let mut exp_part = String::from("e");
        if r.starts_with('+') || r.starts_with('-') {
            exp_part.push_str(&r[..1]);
            r = &r[1..];
        } else if r.starts_with('\u{2212}') {
            // U+2212 MINUS SIGN — normalize to ASCII minus
            exp_part.push('-');
            r = &r['\u{2212}'.len_utf8()..];
        }
        // An underscore immediately after `e`/`E` (or its sign) is a hard
        // syntax error per Raku spec — emit X::Syntax::Confused.
        if r.starts_with('_') {
            return Err(make_confused_error("two terms in a row"));
        }
        if let Some((r2, exp_digits)) = scan_decimal_digits(r) {
            exp_part.push_str(&exp_digits);
            let full = format!("{}{}", clean, exp_part);
            let n: f64 = full.parse().unwrap_or(0.0);
            // Check for imaginary suffix
            if let Some(r3) = strip_imaginary_suffix(r2) {
                return Ok((r3, imaginary(&full, n)));
            }
            return Ok((r2, Expr::Literal(crate::ast::Literal::num(n))));
        }
    }
    // Check for imaginary suffix: 4i / 4\i
    if let Some(r) = strip_imaginary_suffix(rest) {
        let n: i64 = clean.parse().unwrap_or(0);
        return Ok((r, imaginary(&clean, n as f64)));
    }
    // Try i64 first, fall back to BigInt for large integers
    if let Ok(n) = clean.parse::<i64>() {
        Ok((rest, Expr::Literal(crate::ast::Literal::int(n))))
    } else if let Ok(n) = clean.parse::<num_bigint::BigInt>() {
        Ok((rest, Expr::Literal(crate::ast::Literal::bigint(n))))
    } else {
        Ok((rest, Expr::Literal(crate::ast::Literal::int(0))))
    }
}

/// Parse a decimal number literal.
/// In Raku, decimal literals without exponent are Rat, with exponent are Num.
pub(super) fn decimal(input: &str) -> PResult<'_, Expr> {
    check_multi_underscore(input)?;
    let (rest, int_clean) = scan_decimal_digits(input).ok_or_else(|| PError::expected("digits"))?;
    let (rest, _) = parse_char(rest, '.')?;
    // The first character after the dot must be a digit, not an underscore.
    // `4_2._0_1` is parsed as `42._0_1` (method call), not as the number 42.01.
    if !starts_with_decimal_digit(rest) {
        return Err(PError::expected("fraction digits"));
    }
    let (rest, frac_clean) =
        scan_decimal_digits(rest).ok_or_else(|| PError::expected("fraction digits"))?;
    let num_str = format!("{}.{}", int_clean, frac_clean);

    // Check for scientific notation
    let (rest, exp_part) = if rest.starts_with('e') || rest.starts_with('E') {
        let mut r = &rest[1..];
        let mut exp = String::from("e");
        if r.starts_with('+') || r.starts_with('-') {
            exp.push_str(&r[..1]);
            r = &r[1..];
        } else if r.starts_with('\u{2212}') {
            exp.push('-');
            r = &r['\u{2212}'.len_utf8()..];
        }
        if let Some((r2, exp_digits)) = scan_decimal_digits(r) {
            exp.push_str(&exp_digits);
            (r2, Some(exp))
        } else {
            (rest, None)
        }
    } else {
        (rest, None)
    };

    // With scientific notation → Num; without → Rat
    if let Some(exp) = exp_part {
        let full = format!("{}{}", num_str, exp);
        let n: f64 = full.parse().unwrap_or(0.0);
        if let Some(r) = strip_imaginary_suffix(rest) {
            return Ok((r, imaginary(&full, n)));
        }
        Ok((rest, Expr::Literal(crate::ast::Literal::num(n))))
    } else {
        // Check for imaginary suffix first
        let n: f64 = num_str.parse().unwrap_or(0.0);
        if let Some(r) = strip_imaginary_suffix(rest) {
            return Ok((r, imaginary(&num_str, n)));
        }
        // Produce Rat: numerator = int_part * 10^frac_digits + frac_part, denominator = 10^frac_digits
        let frac_digits = frac_clean.len() as u32;
        if frac_digits > 18 {
            // Too many decimal places for i64 — use BigInt to produce an exact Rat
            use num_bigint::BigInt;
            let int_val: BigInt = int_clean.parse().unwrap_or_default();
            let frac_val: BigInt = frac_clean.parse().unwrap_or_default();
            let denom: BigInt = BigInt::from(10).pow(frac_digits);
            let numer = int_val * &denom + frac_val;
            return Ok((
                rest,
                Expr::Literal(crate::ast::Literal::big_rat(numer, denom)),
            ));
        }
        let denom = 10i64.pow(frac_digits);
        // The BigInt arm is selected by whether the parts FIT an i64, not by
        // whether the arithmetic on them overflows. An integer part above
        // `i64::MAX` fails `parse::<i64>()`, and the old `unwrap_or(0)` turned
        // that into a 0 whose `0 * denom + frac` does not overflow — so the
        // `Some` arm produced `0.5` for `1000000000000000000000000000000.5`
        // and the fallback that would have been exact never ran.
        let numer = int_clean
            .parse::<i64>()
            .ok()
            .zip(frac_clean.parse::<i64>().ok())
            .and_then(|(int_val, frac_val)| {
                int_val
                    .checked_mul(denom)
                    .and_then(|v| v.checked_add(frac_val))
            });
        match numer {
            Some(numer) => Ok((rest, Expr::Literal(crate::ast::Literal::rat(numer, denom)))),
            None => {
                // Does not fit an i64 — use BigInt for an exact Rat.
                use num_bigint::BigInt;
                let int_val: BigInt = int_clean.parse().unwrap_or_default();
                let frac_val: BigInt = frac_clean.parse().unwrap_or_default();
                let denom_big: BigInt = BigInt::from(10).pow(frac_digits);
                let numer_big = int_val * &denom_big + frac_val;
                Ok((
                    rest,
                    Expr::Literal(crate::ast::Literal::big_rat(numer_big, denom_big)),
                ))
            }
        }
    }
}

/// Parse a decimal literal starting with `.` (e.g., `.5`, `.5i`, `.123e2`).
/// Without exponent → Rat; with exponent → Num.
pub(super) fn dot_decimal(input: &str) -> PResult<'_, Expr> {
    let (rest, _) = parse_char(input, '.')?;
    // Must be followed by a digit
    let (rest, frac_clean) =
        scan_decimal_digits(rest).ok_or_else(|| PError::expected("fraction digits"))?;
    let num_str = format!("0.{}", frac_clean);

    // Check for scientific notation
    let (rest, exp_part) = if rest.starts_with('e') || rest.starts_with('E') {
        let mut r = &rest[1..];
        let mut exp = String::from("e");
        if r.starts_with('+') || r.starts_with('-') {
            exp.push_str(&r[..1]);
            r = &r[1..];
        } else if r.starts_with('\u{2212}') {
            exp.push('-');
            r = &r['\u{2212}'.len_utf8()..];
        }
        if let Some((r2, exp_digits)) = scan_decimal_digits(r) {
            exp.push_str(&exp_digits);
            (r2, Some(exp))
        } else {
            (rest, None)
        }
    } else {
        (rest, None)
    };

    if let Some(exp) = exp_part {
        let full = format!("{}{}", num_str, exp);
        let n: f64 = full.parse().unwrap_or(0.0);
        if let Some(r) = strip_imaginary_suffix(rest) {
            return Ok((r, imaginary(&full, n)));
        }
        Ok((rest, Expr::Literal(crate::ast::Literal::num(n))))
    } else {
        let n: f64 = num_str.parse().unwrap_or(0.0);
        if let Some(r) = strip_imaginary_suffix(rest) {
            return Ok((r, imaginary(&num_str, n)));
        }
        let frac_digits = frac_clean.len() as u32;
        // Same routing rule as the `<int>.<frac>` branch above, and for the
        // same reason: a fraction too long for an i64 must take the BigInt
        // path. `10i64.pow(frac_digits)` PANICS past 18 digits, so the check
        // has to come first (`say .1234567890123456789012345` aborted with
        // "attempt to multiply with overflow").
        match (
            10i64.checked_pow(frac_digits),
            frac_clean.parse::<i64>().ok(),
        ) {
            (Some(denom), Some(numer)) => {
                Ok((rest, Expr::Literal(crate::ast::Literal::rat(numer, denom))))
            }
            _ => {
                use num_bigint::BigInt;
                let numer: BigInt = frac_clean.parse().unwrap_or_default();
                let denom: BigInt = BigInt::from(10).pow(frac_digits);
                Ok((
                    rest,
                    Expr::Literal(crate::ast::Literal::big_rat(numer, denom)),
                ))
            }
        }
    }
}

/// Parse a generic radix literal: `:36<Unicodez>`
pub(super) fn generic_radix(input: &str) -> PResult<'_, Expr> {
    let Some(r) = input.strip_prefix(':') else {
        return Err(PError::expected("generic radix literal"));
    };
    let Some((r, base_clean)) = scan_decimal_digits(r) else {
        return Err(PError::expected("generic radix literal"));
    };
    let base: u32 = base_clean.parse().unwrap_or(0);
    // The `<` is what makes `:NN<...>` unambiguously a radix literal (a
    // colonpair adverb never has one there), so an out-of-range base is a
    // definite diagnosis rather than a reason to let another alternative try:
    // rakudo raises `X::Syntax::Number::RadixOutOfRange` carrying `.radix`,
    // which `roast/S32-exceptions/misc2.t` matches (`radix => 45`). Backing
    // out softly instead is what left `:45<abcd>` reported as the generic
    // `X::Syntax::Confused` parse-error blob.
    if !(2..=36).contains(&base) {
        if r.starts_with('<') {
            let radix = base_clean.parse::<i64>().unwrap_or(base as i64);
            let after = r.split_once('>').map_or("", |(_, after)| after);
            return Err(PError::from_typed(
                crate::ast::compile_error::CompileError::radix_out_of_range(radix),
            )
            .or_at(after));
        }
        return Err(PError::expected("generic radix base 2..36"));
    }
    let at_body = r;
    let Some(r) = r.strip_prefix('<') else {
        return Err(PError::expected("generic radix literal"));
    };
    let Some(close_pos) = r.find('>') else {
        return Err(PError::expected("closing '>' for generic radix literal"));
    };
    let body = &r[..close_pos];
    // Parse exponent notation: digits*<base>**<exp>
    // The base can be any decimal number (e.g., *10**, *16**, *2**)
    let (digits_body, exponent_base, exponent_scale) = if let Some(star_pos) = body.find('*') {
        let digits = &body[..star_pos];
        let after_star = &body[star_pos + 1..];
        // Parse the exponent base number
        if let Some((after_base, exp_base_clean)) = scan_decimal_digits(after_star) {
            if let Some(after_double_star) = after_base.strip_prefix("**") {
                let exp_part = after_double_star;
                if exp_part.is_empty() {
                    return Err(malformed_radix_number().or_at(at_body));
                }
                let (sign, after_sign) = if let Some(rest) = exp_part.strip_prefix('+') {
                    (1_i64, rest)
                } else if let Some(rest) = exp_part.strip_prefix('-') {
                    (-1_i64, rest)
                } else {
                    (1_i64, exp_part)
                };
                let Some((exp_rest, exp_clean)) = scan_decimal_digits(after_sign) else {
                    return Err(malformed_radix_number().or_at(at_body));
                };
                if !exp_rest.is_empty() {
                    return Err(malformed_radix_number().or_at(at_body));
                }
                let exp_base: u32 = exp_base_clean
                    .parse()
                    .map_err(|_| malformed_radix_number().or_at(at_body))?;
                let exp_abs: i64 = exp_clean
                    .parse()
                    .map_err(|_| malformed_radix_number().or_at(at_body))?;
                (digits, exp_base, sign * exp_abs)
            } else {
                // No ** after base number — not exponent notation
                (body, 10_u32, 0_i64)
            }
        } else {
            // No digits after * — not exponent notation
            (body, 10_u32, 0_i64)
        }
    } else {
        (body, 10_u32, 0_i64)
    };
    // A prefix says the radix of its digits, whatever `base` is: `:8<0xFF>`.
    let (base, digits_body) = match digits_body.get(..2) {
        Some("0b") => (2, &digits_body[2..]),
        Some("0o") => (8, &digits_body[2..]),
        Some("0d") => (10, &digits_body[2..]),
        Some("0x") => (16, &digits_body[2..]),
        _ => (base, digits_body),
    };
    if !is_radix_body(digits_body) {
        return Err(malformed_radix_number().or_at(at_body));
    }

    let mut int_clean = String::new();
    let mut frac_clean = String::new();
    let mut saw_dot = false;
    for (pos, c) in digits_body.chars().enumerate() {
        if c == '_' {
            continue;
        }
        if c == '.' {
            saw_dot = true;
            continue;
        }
        let Some(value) = crate::numeral::digit_value(c).filter(|value| *value < base) else {
            return Err(make_radix_digit_error(base, digits_body, pos).or_at(&r[close_pos + 1..]));
        };
        let digit = char::from_digit(value, 36).unwrap();
        if saw_dot {
            frac_clean.push(digit);
        } else {
            int_clean.push(digit);
        }
    }
    // Fast path for plain integer generic radix literals.
    if !saw_dot && exponent_scale == 0 {
        return Ok((&r[close_pos + 1..], parse_int_radix(&int_clean, base)));
    }

    let base_big = num_bigint::BigInt::from(base);
    let int_value = if int_clean.is_empty() {
        num_bigint::BigInt::from(0_i64)
    } else {
        num_bigint::BigInt::parse_bytes(int_clean.as_bytes(), base)
            .unwrap_or_else(|| num_bigint::BigInt::from(0_i64))
    };
    let frac_value = if frac_clean.is_empty() {
        num_bigint::BigInt::from(0_i64)
    } else {
        num_bigint::BigInt::parse_bytes(frac_clean.as_bytes(), base)
            .unwrap_or_else(|| num_bigint::BigInt::from(0_i64))
    };
    let frac_scale = base_big.pow(frac_clean.len() as u32);
    let frac_is_zero = num_traits::Zero::is_zero(&frac_value);
    let mut numerator = int_value * &frac_scale + frac_value;
    let mut denominator = frac_scale;

    if exponent_scale != 0 {
        let exp_abs = exponent_scale.unsigned_abs() as u32;
        let scale = num_bigint::BigInt::from(exponent_base).pow(exp_abs);
        if exponent_scale > 0 {
            numerator *= scale;
        } else {
            denominator *= scale;
        }
    }

    // A generic radix *literal* whose fractional digits are all zero is an Int,
    // even though the same digits written as a plain literal would be a Rat
    // (`:10<2.0>` is `Int 2`; `2.0` is `Rat 2`) — rakudo's `radcalc` decides on
    // whether the fraction evaluates to zero, not on whether the final value is
    // integral, which is why `:16<f.8*16**2>` stays `Rat` despite being 3968.
    // Without this, `:16<dead_beef*16**8>` came out a Rat big enough to be a
    // BigRat, and every numeric method that only knows `Rat` declined on it.
    if frac_is_zero && num_traits::Zero::is_zero(&(&numerator % &denominator)) {
        return Ok((
            &r[close_pos + 1..],
            Expr::Literal(crate::ast::Literal::integer(numerator / denominator)),
        ));
    }

    Ok((
        &r[close_pos + 1..],
        Expr::Literal(crate::ast::Literal::big_rat(numerator, denominator)),
    ))
}

/// Parse a single Unicode numeric literal (vulgar fractions and superscript digits).
pub(super) fn unicode_numeric_literal(input: &str) -> PResult<'_, Expr> {
    let first = input
        .chars()
        .next()
        .ok_or_else(|| PError::expected("unicode numeric literal"))?;
    // Only a character of a number category is a literal: `一` has a numeric
    // value too, but it is a letter, so it is an identifier.
    if !first.is_numeric() {
        return Err(PError::expected("unicode numeric literal"));
    }
    let rest = &input[first.len_utf8()..];
    // A numeral that is a letter too (`Ⅷ`) may start an identifier; any other
    // is a term of its own, whatever follows it (`㉜X+㉎`).
    if first.is_alphabetic()
        && let Some(next) = rest.chars().next()
        && (next.is_alphanumeric() || next == '_')
        && !is_superscript_digit(next)
    {
        return Err(PError::expected("unicode numeric literal"));
    }
    if let Some((n, d)) = crate::ucd::numeric::unicode_rat_value(first) {
        if let Some(after) = strip_imaginary_suffix(rest) {
            return Ok((after, imaginary(&first.to_string(), n as f64 / d as f64)));
        }
        return Ok((rest, Expr::Literal(crate::ast::Literal::rat(n, d))));
    }
    if let Some(n) = crate::ucd::numeric::unicode_numeric_int_value(first) {
        if let Some(after) = strip_imaginary_suffix(rest) {
            return Ok((after, imaginary(&first.to_string(), n as f64)));
        }
        return Ok((rest, Expr::Literal(crate::ast::Literal::int(n))));
    }
    Err(PError::expected("unicode numeric literal"))
}
