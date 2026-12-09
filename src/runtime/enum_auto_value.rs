//! How an enum declaration numbers its values: an explicit value is the
//! variant's own, and a variant without one takes the next value after the
//! one before it (an integer counts up from 0, a string increments its last
//! character). Shared by the run-time registration (`register_enum_decl`)
//! and the parse-time one of a `my enum` (`register_parse_lexical_enum`),
//! so both give an enum the same values (ADR-20414).

use crate::value::{EnumValue, Value, ValueView};

/// The running state of an enum's value numbering.
#[derive(Default)]
pub(crate) struct EnumAutoValues {
    next_int: i64,
    next_str: Option<String>,
}

impl EnumAutoValues {
    /// The value of a variant that gives no value of its own.
    // Cost: O(|s|) after a string value, s = that value; O(1) otherwise.
    pub(crate) fn auto(&mut self) -> EnumValue {
        let value = match &self.next_str {
            Some(s) => {
                let value = EnumValue::Str(s.clone());
                self.next_str = Some(string_increment(s));
                value
            }
            None => EnumValue::Int(self.next_int),
        };
        self.advance(&value);
        value
    }

    /// The value of a variant that gives `value` (evaluated already), when it
    /// is an integer, a `Bool` or a string; `None` for any other value, which
    /// the caller keeps as a generic one.
    // Cost: O(|s|) for a string `s`; O(1) otherwise.
    pub(crate) fn given(&mut self, value: &Value) -> Option<EnumValue> {
        let value = match value.view() {
            ValueView::Int(i) => {
                self.next_str = None;
                EnumValue::Int(i)
            }
            ValueView::Bool(b) => {
                self.next_str = None;
                EnumValue::Int(i64::from(b))
            }
            ValueView::Str(s) => {
                self.next_str = Some(string_increment(&s));
                EnumValue::Str(s.to_string())
            }
            _ => {
                self.next_str = None;
                return None;
            }
        };
        self.advance(&value);
        Some(value)
    }

    // Cost: O(1).
    fn advance(&mut self, value: &EnumValue) {
        // Wrap instead of panicking when the running counter passes
        // i64::MAX (`enum E (A => 2**63-1, ...)`): the auto-increment past
        // MAX is degenerate, but it must not abort the interpreter.
        if let EnumValue::Int(i) = value {
            self.next_int = i.wrapping_add(1);
        }
    }
}

/// Increment a string by one character (Raku's string increment for enums).
/// "x" -> "y", "z" -> "{", etc.
// Cost: O(|s|).
fn string_increment(s: &str) -> String {
    if s.is_empty() {
        return String::new();
    }
    let mut chars: Vec<char> = s.chars().collect();
    if let Some(last) = chars.last_mut() {
        *last = char::from_u32(*last as u32 + 1).unwrap_or(*last);
    }
    chars.into_iter().collect()
}
