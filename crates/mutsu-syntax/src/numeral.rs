//! The number a text stands for: Raku's `Str.Numeric`.
//!
//! One reader serves every place that turns text into a number — `Str`
//! numification, `val`, a `<...>` word, `:16($text)` — so they accept the same
//! spellings and stop at the same character with the same complaint. It
//! follows Rakudo's reader step by step, because the position and the reason of
//! an `X::Str::Numeric` show which step gave up.
//!
//! Text only, no runtime value, so it lives on the syntax side of the ADR-21905
//! boundary.

use crate::ast::Literal;
use num_bigint::BigInt;
use num_traits::{One, Signed, ToPrimitive, Zero};
use std::borrow::Cow;

/// Why a text is not a number, and the character where the reader stopped.
#[derive(Debug, Clone, PartialEq)]
pub struct NumeralError {
    /// Characters before the place, in the text as given.
    pub pos: usize,
    pub reason: Cow<'static, str>,
}

/// The number `text` stands for; blanks around it do not count, and a text of
/// blanks only is `0`. A vulgar fraction (`½`) is a number when it is the whole
/// text.
// Cost: O(n) for a number of up to 18 digits, else O(n^2) in its digits.
pub fn parse_numeral(text: &str) -> Result<Literal, NumeralError> {
    let body = text.trim_end();
    let start = body.len() - body.trim_start().len();
    if start == body.len() {
        return Ok(Literal::int(0));
    }
    if let Some(number) = short_decimal(&body[start..]) {
        return Ok(number);
    }
    if let Some(number) = vulgar_fraction(text) {
        return Ok(number);
    }
    let mut reader = Reader {
        text: body,
        pos: start,
    };
    reader
        .number()
        .map(Number::into_literal)
        .map_err(|reason| NumeralError {
            pos: text[..reader.pos].chars().count(),
            reason,
        })
}

/// `text` with the decimal digits of every script written as ASCII ones.
// Cost: O(n), n = chars of `text`.
pub fn ascii_digits(text: &str) -> String {
    text.chars()
        .map(|c| crate::ucd::numeric::unicode_decimal_digit_ascii(c).unwrap_or(c))
        .collect()
}

/// The `Rat` of a text that is one vulgar fraction and nothing else.
// Cost: O(1).
fn vulgar_fraction(text: &str) -> Option<Literal> {
    let mut chars = text.chars();
    let c = chars.next().filter(|c| !c.is_ascii())?;
    if chars.next().is_some() || !matches!(c, '¼'..='¾' | '⅐'..='⅞' | '↉') {
        return None;
    }
    let (numerator, denominator) = crate::ucd::numeric::unicode_rat_value(c)?;
    Some(Literal::big_rat(numerator.into(), denominator.into()))
}

/// The value of one digit of any radix: a decimal digit of any script, or a
/// Latin letter, fullwidth ones included.
#[inline]
pub fn digit_value(c: char) -> Option<u32> {
    match c {
        '0'..='9' => Some(c as u32 - '0' as u32),
        'a'..='z' => Some(c as u32 - 'a' as u32 + 10),
        'A'..='Z' => Some(c as u32 - 'A' as u32 + 10),
        _ if c.is_ascii() => None,
        'ａ'..='ｚ' => Some(c as u32 - 'ａ' as u32 + 10),
        'Ａ'..='Ｚ' => Some(c as u32 - 'Ａ' as u32 + 10),
        _ => crate::ucd::numeric::unicode_decimal_digit_value(c),
    }
}

/// A run of digits read by [`read_digits`].
pub struct Digits {
    pub value: BigInt,
    pub count: u32,
    /// The byte after the last digit.
    pub end: usize,
    /// The digits as ASCII, without underscores.
    text: String,
}

/// Reads the digits of `radix` at byte `pos`; a single `_` may stand between
/// two of them. `None` when no digit is there.
// Cost: O(d^2), d = digits.
pub fn read_digits(text: &str, pos: usize, radix: u32) -> Option<Digits> {
    let mut digits = String::new();
    let mut end = pos;
    let mut after_underscore = false;
    for (offset, c) in text[pos..].char_indices() {
        if c == '_' {
            if digits.is_empty() || after_underscore {
                break;
            }
            after_underscore = true;
            continue;
        }
        let Some(value) = digit_value(c).filter(|value| *value < radix) else {
            break;
        };
        digits.push(char::from_digit(value, 36)?);
        after_underscore = false;
        end = pos + offset + c.len_utf8();
    }
    if digits.is_empty() {
        return None;
    }
    // `:1<0>` has a digit, though no number library knows a radix of 1.
    let value = if radix < 2 {
        BigInt::zero()
    } else {
        BigInt::parse_bytes(digits.as_bytes(), radix)?
    };
    Some(Digits {
        value,
        count: u32::try_from(digits.len()).ok()?,
        end,
        text: digits,
    })
}

/// A plain `-12` or `3.25` of at most 18 digits: nearly every text that is a
/// number at all.
fn short_decimal(text: &str) -> Option<Literal> {
    let bytes = text.as_bytes();
    let (negative, bytes) = match bytes.first()? {
        b'-' => (true, &bytes[1..]),
        b'+' => (false, &bytes[1..]),
        _ => (false, bytes),
    };
    if bytes.is_empty() || bytes.len() > 18 {
        return None;
    }
    let (mut value, mut scale, mut fraction) = (0i64, 1i64, false);
    for byte in bytes {
        match byte {
            b'0'..=b'9' => {
                value = value * 10 + i64::from(byte - b'0');
                if fraction {
                    scale *= 10;
                }
            }
            b'.' if !fraction => fraction = true,
            _ => return None,
        }
    }
    let value = if negative { -value } else { value };
    match (fraction, scale) {
        (false, _) => Some(Literal::int(value)),
        (true, 1) => None,
        (true, _) => Some(Literal::rat(value, scale)),
    }
}

/// The kinds of number the reader computes with.
enum Number {
    Int(BigInt),
    Rat(BigInt, BigInt),
    Num(f64),
    Complex(f64, f64),
}

impl Number {
    fn into_literal(self) -> Literal {
        match self {
            Number::Int(n) => Literal::integer(n),
            Number::Rat(n, d) => Literal::big_rat(n, d),
            Number::Num(f) => Literal::num(f),
            Number::Complex(re, im) => Literal::complex(re, im),
        }
    }

    fn to_f64(&self) -> f64 {
        match self {
            Number::Int(n) => n.to_f64().unwrap_or(f64::NAN),
            Number::Rat(n, d) => crate::rational_float::bigrat_to_f64(n, d),
            Number::Num(f) | Number::Complex(f, _) => *f,
        }
    }

    /// The numerator and the denominator, for an exact number.
    fn ratio(&self) -> Option<(BigInt, BigInt)> {
        match self {
            Number::Int(n) => Some((n.clone(), BigInt::one())),
            Number::Rat(n, d) => Some((n.clone(), d.clone())),
            _ => None,
        }
    }
}

type Step<T> = Result<T, Cow<'static, str>>;

struct Reader<'a> {
    /// The text without the blanks after it.
    text: &'a str,
    /// The byte reached; where an error is reported.
    pos: usize,
}

const UNESCAPED_INFINITY: &str = "Imaginary component of 'NaN' or 'Inf' must be followed by \\i";

impl Reader<'_> {
    fn rest(&self) -> &str {
        &self.text[self.pos..]
    }

    fn at_end(&self) -> bool {
        self.pos == self.text.len()
    }

    fn eat(&mut self, token: &str) -> bool {
        let found = self.rest().starts_with(token);
        if found {
            self.pos += token.len();
        }
        found
    }

    /// Reads one sign, and answers whether it is a minus.
    fn sign(&mut self) -> bool {
        !self.eat("+") && (self.eat("-") || self.eat("\u{2212}"))
    }

    fn number(&mut self) -> Step<Number> {
        let real = self.real()?;
        if self.at_end() {
            return Ok(real);
        }
        let number = if self.rest().starts_with(['i', '\\']) {
            match self.imaginary_unit(&real)? {
                true => Number::Complex(0.0, real.to_f64()),
                false => real,
            }
        } else if self.rest().starts_with(['+', '-', '\u{2212}']) {
            // The sign belongs to the imaginary part and is read with it.
            let imaginary = self.real()?;
            if !self.imaginary_unit(&imaginary)? {
                return Err(
                    "imaginary part of complex number must be followed by 'i' or '\\i'".into(),
                );
            }
            Number::Complex(real.to_f64(), imaginary.to_f64())
        } else {
            real
        };
        if self.at_end() {
            Ok(number)
        } else {
            Err("trailing characters after number".into())
        }
    }

    /// Reads the `i` or `\i` after `number`.
    fn imaginary_unit(&mut self, number: &Number) -> Step<bool> {
        if self.eat("\\i") {
            return Ok(true);
        }
        if self.rest().starts_with('i')
            && !number.to_f64().is_finite()
            && matches!(number, Number::Num(_))
        {
            return Err(UNESCAPED_INFINITY.into());
        }
        Ok(self.eat("i"))
    }

    /// A number, or two of them with a `/` between.
    fn real(&mut self) -> Step<Number> {
        let numerator = self.simple()?;
        if !self.eat("/") {
            return Ok(numerator);
        }
        if self.at_end() {
            return Err("denominator expected after '/'".into());
        }
        let denominator = self.simple()?;
        if let (Some((n1, d1)), Some((n2, d2))) = (numerator.ratio(), denominator.ratio()) {
            return Ok(Number::Rat(n1 * d2, d1 * n2));
        }
        let divisor = denominator.to_f64();
        if divisor == 0.0 {
            return Err("Attempt to divide by zero using /".into());
        }
        Ok(Number::Num(numerator.to_f64() / divisor))
    }

    fn simple(&mut self) -> Step<Number> {
        if self.eat("NaN") {
            return Ok(Number::Num(f64::NAN));
        }
        let negative = self.sign();
        if self.eat(":") {
            return self.radix_form(negative);
        }
        for (prefix, radix) in [("0b", 2), ("0o", 8), ("0d", 10), ("0x", 16)] {
            if self.eat(prefix) {
                self.eat("_");
                return self.digits(radix, negative, false);
            }
        }
        if self.eat("Inf") {
            return Ok(Number::Num(if negative {
                f64::NEG_INFINITY
            } else {
                f64::INFINITY
            }));
        }
        self.digits(10, negative, true)
    }

    /// `:16<ff>`, `:16«ff»` or `:16[15,15]`, after the colon.
    fn radix_form(&mut self, negative: bool) -> Step<Number> {
        let Some(radix) = read_digits(self.text, self.pos, 10) else {
            return Err("radix (in decimal) expected after ':'".into());
        };
        self.pos = radix.end;
        let radix = radix.value;
        for (open, close) in [("<", ">"), ("«", "»")] {
            if !self.eat(open) {
                continue;
            }
            let Some(small) = radix.to_u32().filter(|radix| *radix <= 36) else {
                return Err(format!("Cannot convert radix of {radix} (max 36)").into());
            };
            let number = self.digits(small, negative, false)?;
            if !self.eat(close) {
                return Err(format!(
                    "malformed ':{radix}' style radix number, expecting '{close}' after the body"
                )
                .into());
            }
            return Ok(number);
        }
        if !self.eat("[") {
            return Err(format!(
                "malformed ':{radix}' style radix number, expecting '<' or '[' after the base"
            )
            .into());
        }
        let mut value = BigInt::zero();
        while !self.at_end() && !self.rest().starts_with(']') {
            let Some(digit) = read_digits(self.text, self.pos, 10) else {
                return Err(format!(
                    "malformed ':{radix}' style radix number, \
                     expecting comma separated decimal values after opening '['"
                )
                .into());
            };
            self.pos = digit.end;
            if digit.value >= radix {
                let largest = &radix - 1;
                return Err(format!(
                    "digit is larger than {largest} in ':{radix}' style radix number"
                )
                .into());
            }
            value = value * &radix + digit.value;
            self.eat(",");
        }
        if !self.eat("]") {
            return Err(format!(
                "malformed ':{radix}' style radix number, expecting ']' after the body"
            )
            .into());
        }
        Ok(Number::Int(if negative { -value } else { value }))
    }

    /// Digits with an optional fraction, and an exponent (`e3`) or a multiplier
    /// (`*10**3`). Only a number without a radix prefix may start at its point
    /// (`bare_point`).
    fn digits(&mut self, radix: u32, negative: bool, bare_point: bool) -> Step<Number> {
        let mut whole = BigInt::zero();
        let mut spelled = String::from("0");
        if !(bare_point && self.rest().starts_with('.')) {
            let Some(digits) = read_digits(self.text, self.pos, radix) else {
                return Err(if radix == 10 {
                    "base-10 number must begin with valid digits or '.'".into()
                } else {
                    format!("base-{radix} number must begin with valid digits or '.'").into()
                });
            };
            self.pos = digits.end;
            whole = digits.value;
            spelled = digits.text;
        }
        let mut denominator = None;
        if self.eat(".") {
            let Some(digits) = read_digits(self.text, self.pos, radix) else {
                return Err("radix point must be followed by one or more valid digits".into());
            };
            self.pos = digits.end;
            let scale = BigInt::from(radix).pow(digits.count);
            whole = whole * &scale + digits.value;
            denominator = Some(scale);
            spelled.push('.');
            spelled.push_str(&digits.text);
        }
        if self.rest().starts_with(['e', 'E']) {
            return self.exponent(radix, negative, spelled);
        }
        if negative {
            whole = -whole;
        }
        let number = match denominator {
            Some(denominator) => Number::Rat(whole, denominator),
            None => Number::Int(whole),
        };
        if self.rest().starts_with('*') && !self.rest().starts_with("**") {
            return self.multiplier(number);
        }
        Ok(number)
    }

    fn exponent(&mut self, radix: u32, negative: bool, mut spelled: String) -> Step<Number> {
        if radix != 10 {
            return Err(format!(
                "'E' or 'e' style exponent only allowed on decimal (base-10) numbers, not base-{radix}"
            )
            .into());
        }
        self.pos += 1;
        spelled.push_str(if self.sign() { "e-" } else { "e" });
        let Some(digits) = read_digits(self.text, self.pos, 10) else {
            return Err("'E' or 'e' must be followed by decimal (base-10) integer".into());
        };
        self.pos = digits.end;
        spelled.push_str(&digits.text);
        // The whole spelling at once: a mantissa times a power of ten rounds twice.
        let value: f64 = spelled.parse().unwrap_or(f64::NAN);
        Ok(Number::Num(if negative { -value } else { value }))
    }

    /// `number` times the power after the `*` at the reader's place.
    fn multiplier(&mut self, number: Number) -> Step<Number> {
        self.pos += 1;
        let Number::Int(base) = self.simple()? else {
            return Err("'*' multiplier base must be an integer".into());
        };
        if !self.eat("**") {
            return Err("'*' multiplier base must be followed by '**' and exponent".into());
        }
        let Number::Int(exponent) = self.simple()? else {
            return Err("'**' multiplier exponent must be an integer".into());
        };
        // A power that no memory holds is refused, not computed.
        let size = exponent.magnitude().to_u32();
        let Some(size) = size.filter(|size| u64::from(*size) * base.bits() <= 1 << 26) else {
            return Err("'**' multiplier exponent is too large".into());
        };
        let power = base.pow(size);
        let (numerator, denominator) = match number {
            Number::Rat(n, d) => (n, Some(d)),
            Number::Int(n) => (n, None),
            other => return Ok(other),
        };
        Ok(match (exponent.is_negative(), denominator) {
            (false, None) => Number::Int(numerator * power),
            (false, Some(d)) => Number::Rat(numerator * power, d),
            (true, d) => Number::Rat(numerator, d.unwrap_or_else(BigInt::one) * power),
        })
    }
}

/// Escape control characters the way Raku renders them inside an
/// `X::Str::Numeric.source-indicator` (backspace -> `\b`, tab -> `\t`, ...),
/// leaving printable characters untouched.
pub fn escape_for_source_indicator(s: &str) -> String {
    let mut out = String::new();
    for c in s.chars() {
        match c {
            '\u{8}' => out.push_str("\\b"),
            '\t' => out.push_str("\\t"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\u{c}' => out.push_str("\\f"),
            '\0' => out.push_str("\\0"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\x[{:X}]", c as u32)),
            c => out.push(c),
        }
    }
    out
}

/// The position marker of a source indicator, and the text around it.
///
/// Rakudo picks the marker by whether the error stream is a terminal: a
/// terminal gets the coloured `U+23CF` form, anything else (a pipe, a file,
/// a test harness) the plain `<HERE>`. Returns `(marker, indicated, tail)`: the
/// marker spelled in the quoted source, the marker spelled in the
/// `(indicated by ...)` clause, and the text that closes the quoted source.
// Cost: O(1).
fn source_marker_forms() -> (&'static str, &'static str, &'static str) {
    use std::io::IsTerminal;
    if std::io::stderr().is_terminal() {
        (
            "\u{1b}[32m\u{23CF}\u{1b}[31m",
            "\u{23CF}\u{1b}[0m",
            "\u{1b}[0m",
        )
    } else {
        ("<HERE>", "<HERE>", "")
    }
}

/// Build the `source-indicator` string Raku attaches to an `X::Str::Numeric`:
/// the source split at character position `pos` with a marker showing where
/// numification stopped, control characters escaped. For example, with stderr
/// not a terminal, `("5 foo", 1)` yields `in '5<HERE> foo' (indicated by <HERE>)`;
/// on a terminal the marker is the coloured `U+23CF` (see `source_marker_forms`).
pub fn build_source_indicator(source: &str, pos: usize) -> String {
    let good: String = source.chars().take(pos).collect();
    let bad: String = source.chars().skip(pos).collect();
    let (marker, indicated, tail) = source_marker_forms();
    format!(
        "in '{}{}{}{}' (indicated by {})",
        escape_for_source_indicator(&good),
        marker,
        escape_for_source_indicator(&bad),
        tail,
        indicated
    )
}
