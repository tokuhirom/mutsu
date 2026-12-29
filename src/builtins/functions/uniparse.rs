use crate::value::{RuntimeError, Value};
use std::collections::HashMap;

/// The character a code point label (UAX #44: `<control-000A>`,
/// `<reserved-0378>`, `<private-use-E000>`) stands for. As in rakudo, the
/// label's kind is not checked against the character.
// Cost: O(n), n = length of the name.
fn code_point_label(name: &str) -> Option<char> {
    let label = name.strip_prefix('<')?.strip_suffix('>')?;
    let (kind, code) = label.rsplit_once('-')?;
    let known = ["control", "reserved", "private-use"]
        .iter()
        .any(|known| known.eq_ignore_ascii_case(kind));
    if !known || !code.bytes().all(|b| b.is_ascii_hexdigit()) {
        return None;
    }
    char::from_u32(u32::from_str_radix(code, 16).ok()?)
}

/// Implementation of `uniparse` / `parse-names`: takes a comma-separated list
/// of Unicode character names and returns the corresponding string.
/// Returns a Failure wrapping X::Str::InvalidCharName for unknown names.
pub(crate) fn uniparse_impl(input: &str) -> Result<Value, RuntimeError> {
    if input.is_empty() {
        return Ok(Value::str_from(""));
    }
    let mut result = String::new();
    for part in input.split(',') {
        let name = part.trim();
        if name.is_empty() {
            continue;
        }
        if let Some(c) = code_point_label(name) {
            result.push(c);
        } else if let Some(s) = crate::token_kind::lookup_unicode_name_string(name) {
            result.push_str(&s);
        } else {
            // Return a Failure wrapping X::Str::InvalidCharName
            let mut attrs = HashMap::new();
            attrs.insert("name".to_string(), Value::str_from(name));
            let msg = format!("Unrecognized character name [{}]", name);
            attrs.insert("message".to_string(), Value::str_from(&msg));
            let ex = Value::make_instance(crate::sym!("X::Str::InvalidCharName"), attrs);
            let mut failure_attrs = HashMap::new();
            failure_attrs.insert("exception".to_string(), ex);
            return Ok(crate::value::failure_class::new_failure(failure_attrs));
        }
    }
    Ok(Value::str(result))
}
