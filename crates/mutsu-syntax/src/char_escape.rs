//! The codepoint escapes `\c`, `\x` and `\o`, decoded in one place for the
//! quotes and the regexes.
//!
//! The spellings are the same in both languages; what differs is only how a
//! malformed one is reported ([`EscapeHome`]).

use std::fmt;

/// The language an escape is written in, which decides the wording and the
/// type of its error.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EscapeHome {
    Quote,
    Regex,
}

/// Why a codepoint escape denotes nothing.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CharEscapeError {
    /// `\x[zz]`, `\o`: no number follows the letter.
    Sequence(char),
    /// `\1`: a capture of Perl 5, here with the digit it names.
    Capture(char),
    /// `\x[41,zz]`: the list stops being one before its `]`.
    UnclosedList(char),
    /// `\o[8]`: decimal digits that are no octal number.
    Number(String),
    /// `\c!`, `\c[]`, `\c[12ab]`: neither a number, a control character nor a
    /// name.
    Character,
    /// `\c[no such name]`
    Name(String),
    /// A number that is no codepoint.
    OutOfBounds(u64),
    /// A surrogate, which no string holds (#14416).
    Surrogate(u32),
}

impl CharEscapeError {
    /// The exception type rakudo raises.
    // Cost: O(1).
    pub fn type_name(&self, home: EscapeHome) -> &'static str {
        match self {
            Self::Sequence(_) if home == EscapeHome::Quote => "X::Backslash::UnrecognizedSequence",
            Self::UnclosedList(_) if home == EscapeHome::Quote => "X::Comp::FailGoal",
            Self::Capture(_) => "X::Backslash::UnrecognizedSequence",
            Self::OutOfBounds(_) => "X::AdHoc",
            Self::Surrogate(_) => "X::InvalidCodepoint",
            _ => "X::Comp::AdHoc",
        }
    }

    // Cost: O(n), n = length of the quoted name or number.
    pub fn message(&self, home: EscapeHome) -> String {
        match self {
            Self::UnclosedList(letter) if home == EscapeHome::Quote => {
                let kind = if letter.eq_ignore_ascii_case(&'x') {
                    "hex"
                } else {
                    "octal"
                };
                format!("Unable to parse expression in {kind} character; couldn't find final ']'")
            }
            Self::Sequence(letter) | Self::UnclosedList(letter) => {
                format!("Unrecognized backslash sequence: '\\{letter}'")
            }
            Self::Capture(digit) => format!(
                "Unrecognized backslash sequence: '\\{digit}'. Did you mean {}?",
                capture_spelling(*digit)
            ),
            Self::Number(digits) => format!("'{digits}' is not a valid number"),
            Self::Character => "Unrecognized \\c character".to_string(),
            Self::Name(name) if home == EscapeHome::Quote => {
                format!("Unrecognized character name [{name}]")
            }
            Self::Name(name) => format!("Unrecognized character name '{name}'"),
            Self::OutOfBounds(value) => {
                format!("chr codepoint {value} (0x{value:X}) is out of bounds")
            }
            Self::Surrogate(value) => crate::codepoint::surrogate_message(i64::from(*value)),
        }
    }
}

/// How Raku spells the capture Perl 5 calls `\digit`: `\1` is `$0`.
// Cost: O(1).
pub fn capture_spelling(digit: char) -> String {
    let number = digit.to_digit(10).unwrap_or_default();
    format!("${}", number.saturating_sub(1))
}

impl fmt::Display for CharEscapeError {
    // Cost: O(n), n = length of the message.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message(EscapeHome::Quote))
    }
}

/// A well-formed escape: the numbers it lists (a surrogate among them is not
/// refused yet, because a character class may use one as a range endpoint)
/// and the bytes its spelling takes after the letter.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CharEscape {
    pub codepoints: Vec<u32>,
    pub len: usize,
}

impl CharEscape {
    /// The text the escape denotes.
    // Cost: O(n), n = number of codepoints.
    pub fn text(&self) -> Result<String, CharEscapeError> {
        self.codepoints
            .iter()
            .map(|&value| char::from_u32(value).ok_or(CharEscapeError::Surrogate(value)))
            .collect()
    }
}

/// Read the escape `letter` (`c`, `x`, `o`, or the upper case that negates one
/// in a regex) whose body starts at `rest`.
// Cost: O(n), n = length of the escape.
pub fn read(letter: char, rest: &str) -> Result<CharEscape, CharEscapeError> {
    let named = letter.eq_ignore_ascii_case(&'c');
    let mut codepoints = Vec::new();
    if let Some(inner) = rest.strip_prefix('[') {
        let Some(end) = inner.find(']') else {
            return Err(if named {
                CharEscapeError::Character
            } else {
                CharEscapeError::UnclosedList(letter)
            });
        };
        let body = &inner[..end];
        if named {
            // Every spelling is judged before any name is looked up.
            let parts: Vec<&str> = body.split(',').map(str::trim).collect();
            if !parts.iter().all(|part| is_character_spec(part)) {
                return Err(CharEscapeError::Character);
            }
            for part in parts {
                push_named(part, &mut codepoints)?;
            }
        } else {
            for part in body.split(',').map(str::trim) {
                match number(part, letter) {
                    Err(CharEscapeError::Sequence(_)) if !codepoints.is_empty() => {
                        return Err(CharEscapeError::UnclosedList(letter));
                    }
                    value => codepoints.push(value?),
                }
            }
        }
        return Ok(CharEscape {
            codepoints,
            len: end + 2,
        });
    }
    if named && let Some(control @ '?'..='Z') = rest.chars().next() {
        // `\c@` is NUL, `\cA` is SOH, `\c?` is DEL.
        return Ok(CharEscape {
            codepoints: vec![control as u32 ^ 64],
            len: 1,
        });
    }
    let hexadecimal = letter.eq_ignore_ascii_case(&'x');
    let digits = &rest[..number_length(rest, if hexadecimal { 16 } else { 10 })];
    let value = if named {
        integer(digits).ok_or(CharEscapeError::Character)??
    } else {
        number(digits, letter)?
    };
    Ok(CharEscape {
        codepoints: vec![value],
        len: digits.len(),
    })
}

/// The text an escape's body can take from `chars`, which stand after its
/// letter: up to the `]`, or the run of digits.
// Cost: O(n), n = length of the body.
pub fn escape_body(mut chars: impl Iterator<Item = char>) -> String {
    let mut body = String::new();
    let Some(first) = chars.next() else {
        return body;
    };
    body.push(first);
    if first == '[' {
        for ch in chars {
            body.push(ch);
            if ch == ']' {
                break;
            }
        }
    } else {
        body.extend(chars.take_while(|c| c.is_ascii_hexdigit() || *c == '_'));
    }
    body
}

/// Whether anything after the letter could be the escape's body. A character
/// class reads `<[\x]>` as the letter itself.
// Cost: O(1).
pub fn has_number(letter: char, next: Option<char>) -> bool {
    let radix = if letter.eq_ignore_ascii_case(&'x') {
        16
    } else {
        10
    };
    next.is_some_and(|c| c == '[' || c.is_digit(radix))
}

/// The bytes that `body`, a bracketed list of numerals that is none, holds up to
/// the end of its last numeral (`[41,zz]`: 3).
// Cost: O(n), n = length of the list.
pub fn list_length(body: &str, radix: u32) -> usize {
    let mut end = usize::from(body.starts_with('['));
    let mut next = end;
    loop {
        let entry = body[next..].trim_start();
        let length = number_length(entry, radix);
        if length == 0 {
            return end;
        }
        end = body.len() - entry.len() + length;
        let Some(after) = body[end..].trim_start().strip_prefix(',') else {
            return end;
        };
        next = body.len() - after.len();
    }
}

/// The bytes of the numeral `text` starts with: digits, with a single `_`
/// between two of them.
// Cost: O(n), n = length of the numeral.
fn number_length(text: &str, radix: u32) -> usize {
    let mut end = 0;
    let mut chars = text.char_indices().peekable();
    while let Some((index, ch)) = chars.next() {
        let separator =
            ch == '_' && end > 0 && chars.peek().is_some_and(|(_, next)| next.is_digit(radix));
        if !ch.is_digit(radix) && !separator {
            break;
        }
        end = index + 1;
    }
    end
}

/// The value of a numeral of `radix`, `None` when the text is not one.
// Cost: O(n), n = length of the numeral.
fn numeral(text: &str, radix: u32) -> Option<Result<u32, CharEscapeError>> {
    if text.is_empty() || number_length(text, radix) != text.len() {
        return None;
    }
    let value = text
        .chars()
        .filter_map(|c| c.to_digit(radix))
        .fold(0u64, |value, digit| {
            value
                .saturating_mul(u64::from(radix))
                .saturating_add(u64::from(digit))
        });
    Some(if value > u64::from(u32::from(char::MAX)) {
        Err(CharEscapeError::OutOfBounds(value))
    } else {
        Ok(value as u32)
    })
}

/// The value of one `\x` or `\o` numeral.
// Cost: O(n), n = length of the numeral.
fn number(text: &str, letter: char) -> Result<u32, CharEscapeError> {
    if letter.eq_ignore_ascii_case(&'x') {
        return numeral(text, 16).ok_or(CharEscapeError::Sequence(letter))?;
    }
    match numeral(text, 8) {
        Some(value) => value,
        // An octal escape takes decimal digits and judges them afterwards.
        None if numeral(text, 10).is_some() => Err(CharEscapeError::Number(text.to_string())),
        None => Err(CharEscapeError::Sequence(letter)),
    }
}

/// The value of an integer literal (`65`, `0x41`, `0b1_0`).
// Cost: O(n), n = length of the literal.
fn integer(text: &str) -> Option<Result<u32, CharEscapeError>> {
    for (prefix, radix) in [("0x", 16), ("0o", 8), ("0b", 2), ("0d", 10)] {
        if let Some(digits) = text.strip_prefix(prefix) {
            return numeral(digits.strip_prefix('_').unwrap_or(digits), radix);
        }
    }
    numeral(text, 10)
}

/// Whether an entry of `\c[…]` is spelled as an integer or a name. A `#`
/// starts a comment there, so no name holds one.
// Cost: O(n), n = length of the entry.
fn is_character_spec(part: &str) -> bool {
    match part.chars().next() {
        Some(first) if first.is_alphabetic() || first == '_' => !part.contains('#'),
        Some(_) => integer(part).is_some(),
        None => false,
    }
}

// Cost: O(n), n = length of the entry.
fn push_named(part: &str, codepoints: &mut Vec<u32>) -> Result<(), CharEscapeError> {
    if let Some(value) = integer(part) {
        codepoints.push(value?);
        return Ok(());
    }
    // The name table ignores the width of the spaces; the escape does not.
    let text = (!part.contains("  "))
        .then(|| crate::token_kind::lookup_unicode_name_string(part))
        .flatten()
        .ok_or_else(|| CharEscapeError::Name(part.to_string()))?;
    codepoints.extend(text.chars().map(u32::from));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    // Cost: O(n), n = length of the source.
    fn text(letter: char, source: &str) -> Result<(String, &str), CharEscapeError> {
        let escape = read(letter, source)?;
        Ok((escape.text()?, &source[escape.len..]))
    }

    #[test]
    fn well_formed_escapes() {
        for (letter, source, expected) in [
            ('x', "[0_41, 42]tail", ("AB", "tail")),
            ('o', "[1_01,102]tail", ("AB", "tail")),
            ('x', "41_42tail", ("\u{4142}", "tail")),
            ('x', "41__42", ("A", "__42")),
            ('c', "65,66", ("A", ",66")),
            ('c', "[65, DIGIT ONE,0x42]!", ("A1B", "!")),
            ('c', "[1_0]", ("\n", "")),
            ('c', "?x", ("\u{7f}", "x")),
            ('c', "Zx", ("\u{1a}", "x")),
        ] {
            assert_eq!(
                text(letter, source),
                Ok((expected.0.to_string(), expected.1)),
                "\\{letter}{source}"
            );
        }
    }

    #[test]
    fn malformed_escapes() {
        use CharEscapeError::*;
        for (letter, source, expected) in [
            ('x', "[]", Sequence('x')),
            ('x', "[41_]", Sequence('x')),
            ('x', "[_41]", Sequence('x')),
            ('x', "[4__1]", Sequence('x')),
            ('x', "", Sequence('x')),
            ('x', "[41,QQ]", UnclosedList('x')),
            ('x', "[41,,42]", UnclosedList('x')),
            ('x', "[41", UnclosedList('x')),
            ('x', "[110000]", OutOfBounds(0x110000)),
            ('x', "[D800]", Surrogate(0xD800)),
            ('o', "[101,9]", Number("9".to_string())),
            ('o', "9", Number("9".to_string())),
            ('o', "[a]", Sequence('o')),
            ('c', "[]", Character),
            ('c', "[LF,]", Character),
            ('c', "[12ab]", Character),
            ('c', "[LF", Character),
            ('c', "a", Character),
            ('c', "!", Character),
            ('c', "[LF,nosuch]", Name("nosuch".to_string())),
        ] {
            assert_eq!(text(letter, source), Err(expected), "\\{letter}{source}");
        }
    }
}
