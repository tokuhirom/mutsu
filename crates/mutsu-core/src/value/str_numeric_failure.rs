//! Why a string is not a number: the position and the reason of an
//! `X::Str::Numeric`.
//!
//! [`super::str_numeric::parse_raku_str_to_numeric`] answers only whether a
//! string is a number. This is the scanner behind the message of the ones that
//! are not. It reads the same grammar from the left and stops at the first
//! character that cannot continue it, as Rakudo's `Str.val` does.

use crate::ucd::numeric::unicode_decimal_digit_value;

/// Where the scan stopped (a character index) and what was missing there.
type Stop = (usize, String);

/// The position and reason of the failure to read `text` as a number. The
/// caller has established that `text` is not one.
// Cost: O(n), n = chars of `text`.
pub(super) fn classify(text: &str) -> Stop {
    let mut scan = Scan {
        chars: text.chars().collect(),
        pos: 0,
    };
    match scan.number() {
        Err(stop) => stop,
        Ok(()) => (scan.pos, "trailing characters after number".to_string()),
    }
}

struct Scan {
    chars: Vec<char>,
    pos: usize,
}

/// The base a `0b` / `0o` / `0d` / `0x` prefix names.
fn prefix_base(letter: char) -> Option<u32> {
    match letter {
        'b' | 'B' => Some(2),
        'o' | 'O' => Some(8),
        'd' | 'D' => Some(10),
        'x' | 'X' => Some(16),
        _ => None,
    }
}

/// Whether `c` is a digit of `base`: a decimal digit of any script, or a letter.
fn is_digit(c: char, base: u32) -> bool {
    match unicode_decimal_digit_value(c) {
        Some(value) => value < base,
        None => base > 10 && c.is_digit(base),
    }
}

impl Scan {
    fn peek(&self, ahead: usize) -> Option<char> {
        self.chars.get(self.pos + ahead).copied()
    }

    fn stop<T>(&self, reason: impl Into<String>) -> Result<T, Stop> {
        Err((self.pos, reason.into()))
    }

    /// Step over `word` when it comes next.
    fn eat(&mut self, word: &str) -> bool {
        let found = word
            .chars()
            .enumerate()
            .all(|(i, c)| self.peek(i) == Some(c));
        if found {
            self.pos += word.chars().count();
        }
        found
    }

    fn sign(&mut self) -> bool {
        let signed = matches!(self.peek(0), Some('+' | '-' | '\u{2212}'));
        self.pos += usize::from(signed);
        signed
    }

    /// Digits of `base`, single underscores between them. Whether there was one.
    fn digits(&mut self, base: u32) -> bool {
        let start = self.pos;
        while self.peek(0).is_some_and(|c| is_digit(c, base)) {
            self.pos += 1;
            if self.peek(0) == Some('_') && self.peek(1).is_some_and(|c| is_digit(c, base)) {
                self.pos += 1;
            }
        }
        self.pos > start
    }

    /// The digits of `base` a number must begin with.
    fn leading_digits(&mut self, base: u32) -> Result<(), Stop> {
        if self.digits(base) {
            return Ok(());
        }
        self.stop(format!(
            "base-{base} number must begin with valid digits or '.'"
        ))
    }

    /// `.` and the digits that must follow it.
    fn fraction(&mut self, base: u32) -> Result<(), Stop> {
        if !self.eat(".") || self.digits(base) {
            return Ok(());
        }
        self.stop("radix point must be followed by one or more valid digits")
    }

    /// The whole string: a real number, or a complex one, between white space.
    fn number(&mut self) -> Result<(), Stop> {
        self.white_space();
        self.real()?;
        if matches!(self.peek(0), Some('+' | '-' | '\u{2212}')) {
            self.real()?;
            if !self.eat("i") && !self.eat("\\i") {
                return self
                    .stop("imaginary part of complex number must be followed by 'i' or '\\i'");
            }
        } else if !self.eat("i") {
            self.eat("\\i");
        }
        // White space may end the string; before anything else it is itself
        // the first trailing character.
        let end = self.pos;
        self.white_space();
        if self.pos < self.chars.len() {
            self.pos = end;
        }
        Ok(())
    }

    fn white_space(&mut self) {
        while self.peek(0).is_some_and(char::is_whitespace) {
            self.pos += 1;
        }
    }

    /// `simple`, `simple*base**exponent`, `simple/simple`.
    fn real(&mut self) -> Result<(), Stop> {
        self.simple()?;
        if self.eat("*") {
            self.simple()?;
            if !self.eat("**") {
                return self.stop("'*' multiplier base must be followed by '**' and exponent");
            }
            self.simple()?;
        }
        if self.eat("/") {
            if self.peek(0).is_none() {
                return self.stop("denominator expected after '/'");
            }
            self.simple()?;
        }
        Ok(())
    }

    /// One signed numeral: `:16<..>`, `0x..`, `Inf`, `NaN` or a decimal.
    fn simple(&mut self) -> Result<(), Stop> {
        self.sign();
        if self.eat("Inf") || self.eat("NaN") {
            return Ok(());
        }
        if self.eat(":") {
            return self.radix_literal();
        }
        if self.peek(0) == Some('0')
            && let Some(base) = self.peek(1).and_then(prefix_base)
        {
            self.pos += 2;
            // `0x_1` is a number.
            if self.peek(0) == Some('_') && self.peek(1).is_some_and(|c| is_digit(c, base)) {
                self.pos += 1;
            }
            self.leading_digits(base)?;
            return self.fraction(base);
        }
        if self.peek(0) != Some('.') {
            self.leading_digits(10)?;
        }
        self.fraction(10)?;
        if self.eat("e") || self.eat("E") {
            self.sign();
            if !self.digits(10) {
                return self.stop("'E' or 'e' must be followed by decimal (base-10) integer");
            }
        }
        Ok(())
    }

    /// What follows the `:` of `:16<F.8>`.
    fn radix_literal(&mut self) -> Result<(), Stop> {
        let start = self.pos;
        if !self.digits(10) {
            return self.stop("radix (in decimal) expected after ':'");
        }
        let written: String = self.chars[start..self.pos].iter().collect();
        let (close, named) = match self.peek(0) {
            Some('<') => ('>', written.as_str()),
            // Rakudo leaves the base out of this form's message.
            Some('\u{ab}') => ('\u{bb}', ""),
            _ => {
                return self.stop(format!(
                    "malformed ':{written}' style radix number, expecting '<' or '[' after the base"
                ));
            }
        };
        self.pos += 1;
        let base = written
            .chars()
            .filter_map(unicode_decimal_digit_value)
            .fold(0u32, |base, digit| {
                base.saturating_mul(10).saturating_add(digit)
            });
        if base > 36 {
            return self.stop(format!("Cannot convert radix of {written} (max 36)"));
        }
        self.leading_digits(base)?;
        self.fraction(base)?;
        if self.peek(0) != Some(close) {
            return self.stop(format!(
                "malformed ':{named}' style radix number, expecting '{close}' after the body"
            ));
        }
        self.pos += 1;
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::classify;

    #[test]
    fn stops_where_the_grammar_does() {
        for (text, pos, reason) in [
            ("5 foo", 1, "trailing characters after number"),
            ("1__2", 1, "trailing characters after number"),
            ("1e5_", 3, "trailing characters after number"),
            (
                "foo",
                0,
                "base-10 number must begin with valid digits or '.'",
            ),
            ("0b1_", 3, "trailing characters after number"),
            (
                "0xg",
                2,
                "base-16 number must begin with valid digits or '.'",
            ),
            (
                ":3<>",
                3,
                "base-3 number must begin with valid digits or '.'",
            ),
            (":37<1>", 4, "Cannot convert radix of 37 (max 36)"),
            (
                "1.x",
                2,
                "radix point must be followed by one or more valid digits",
            ),
            ("1/", 2, "denominator expected after '/'"),
        ] {
            assert_eq!(classify(text), (pos, reason.to_string()), "{text}");
        }
    }
}
