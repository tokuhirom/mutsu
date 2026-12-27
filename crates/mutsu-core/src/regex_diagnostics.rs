//! Runtime-free constructors for structural regex diagnostics.

use crate::char_escape::{CharEscapeError, EscapeHome};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value};
use std::collections::HashMap;

pub fn make_solitary_quantifier_error() -> RuntimeError {
    let msg = "Quantifier quantifies nothing";
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::SolitaryQuantifier"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

pub fn make_solitary_tilde_quantifier_error() -> RuntimeError {
    make_solitary_quantifier_error()
}

pub fn make_non_quantifiable_error() -> RuntimeError {
    let msg = "Can only quantify a construct that produces a match";
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::NonQuantifiable"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// `X::Syntax::Regex::NullRegex` — a regex (or one of its alternation /
/// conjunction branches, or a group body) that matches nothing syntactically,
/// e.g. `/ /`, `/ a | /`, `/ () /`, `s//b/`. Raku rejects these at parse time.
/// A *single leading* empty alternation branch is allowed for alignment
/// (`/ | a /`), so callers pass `allow_leading_empty` accordingly.
pub fn make_null_regex_error() -> RuntimeError {
    let msg = "Null regex not allowed. Please use .comb if you wanted to produce a\nsequence of characters from a string.";
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::NullRegex"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// `X::Comp::FailGoal`: a group of a regex, `( ... )` or `[ ... ]`, is not
/// closed. The regex parser does not know the line of the unit it is on, so
/// the message leaves out rakudo's "(corresponding starter was at line N)".
// Cost: O(1).
pub fn make_unclosed_group_error(open: char, close: char) -> RuntimeError {
    let dba = format!("metachar:sym<{open} {close}>");
    let goal = format!("'{close}'");
    let msg = format!("Unable to parse expression in {dba}; couldn't find final {goal}");
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("dba".to_string(), Value::str(dba));
    attrs.insert("goal".to_string(), Value::str(goal));
    let ex = Value::make_instance(crate::sym!("X::Comp::FailGoal"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

pub fn make_unrecognized_metachar_error(metachar: char) -> RuntimeError {
    let msg =
        format!("Unrecognized regex metacharacter {metachar} (must be quoted to match literally)");
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("metachar".to_string(), Value::str(metachar.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::UnrecognizedMetachar"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// The `X::Syntax::Regex::UnrecognizedMetachar` exception *value* (not wrapped
/// in a `RuntimeError`), for use as an accumulated sorrow.
pub fn unrecognized_metachar_exception(metachar: char) -> Value {
    let msg =
        format!("Unrecognized regex metacharacter {metachar} (must be quoted to match literally)");
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg));
    attrs.insert("metachar".to_string(), Value::str(metachar.to_string()));
    Value::make_instance(crate::sym!("X::Syntax::Regex::UnrecognizedMetachar"), attrs)
}

/// The `X::Syntax::Regex::MalformedRange` exception value, recorded as a sorrow
/// when a `** N..M` quantifier range has a malformed (e.g. negative) endpoint.
pub fn malformed_range_exception() -> Value {
    let msg = "Malformed Range. If attempting to use variables for end points, \
               wrap the entire range in curly braces."
        .to_string();
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg));
    Value::make_instance(crate::sym!("X::Syntax::Regex::MalformedRange"), attrs)
}

/// The fatal "couldn't find final '/'" panic value. Once a sorrow has been
/// accumulated, the parser bails out here rather than surfacing a later
/// sub-diagnostic as the top-level error.
pub fn regex_unparseable_panic_value() -> Value {
    let msg = "Unable to parse regex; couldn't find final '/'".to_string();
    let mut attrs = HashMap::new();
    attrs.insert("payload".to_string(), Value::str(msg.clone()));
    attrs.insert("message".to_string(), Value::str(msg));
    Value::make_instance(crate::sym!("X::AdHoc"), attrs)
}

/// The error of [`regex_unparseable_panic_value`].
pub fn regex_unparseable_error() -> RuntimeError {
    let mut error = RuntimeError::new("Unable to parse regex; couldn't find final '/'");
    error.exception = Some(Box::new(regex_unparseable_panic_value()));
    error
}

/// The `::` and `:::` backtrack controls, which rakudo reserves.
// Cost: O(1).
pub fn make_backtrack_control_nyi_error(control: &str) -> RuntimeError {
    make_comp_adhoc_error(format!("{control} not yet implemented"))
}

/// `a % ','`: a separator goes between the matches of a quantifier.
// Cost: O(1).
pub fn make_missing_quantifier_error(separator: &str) -> RuntimeError {
    make_comp_adhoc_error(format!(
        "Missing quantifier on the left argument of {separator}"
    ))
}

/// `<~~0>` and `<~~name>`: recursion into a capture.
// Cost: O(1).
pub fn make_capture_recursion_nyi_error() -> RuntimeError {
    make_comp_adhoc_error(
        "Sorry, ~~ regex assertion with a capture is not yet implemented".to_string(),
    )
}

/// An `X::Comp::AdHoc` that says `msg`.
// Cost: O(l), l = length of the message.
fn make_comp_adhoc_error(msg: String) -> RuntimeError {
    let attrs = HashMap::from([
        ("payload".to_string(), Value::str(msg.clone())),
        ("message".to_string(), Value::str(msg.clone())),
    ]);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Comp::AdHoc"),
        attrs,
    )));
    err
}

/// `<sym>` in a regex that is no `:sym<...>` candidate of a proto.
// Cost: O(1).
pub fn make_sym_outside_proto_error() -> RuntimeError {
    make_comp_adhoc_error("Can only use <sym> token in a proto regex".to_string())
}

/// `a ** 9..8`: no count satisfies the range.
// Cost: O(1).
pub fn make_empty_quantifier_range_error() -> RuntimeError {
    let msg = "Cannot use empty Range as quantifier";
    let attrs = HashMap::from([
        ("message".to_string(), Value::str(msg.to_string())),
        ("empty-range".to_string(), Value::TRUE),
    ]);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Syntax::Regex::QuantifierValue"),
        attrs,
    )));
    err
}

pub fn make_unrecognized_modifier_error(modifier: &str) -> RuntimeError {
    let msg = format!("Unrecognized regex modifier :{modifier}");
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("modifier".to_string(), Value::str(modifier.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::UnrecognizedModifier"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

pub fn make_solitary_backtrack_control_error() -> RuntimeError {
    let msg = "Backtrack control ':' does not seem to have a preceding atom to control";
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.to_string()));
    let ex = Value::make_instance(
        crate::sym!("X::Syntax::Regex::SolitaryBacktrackControl"),
        attrs,
    );
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// The error of a malformed codepoint escape (`\c[no such name]`, `\x[zz]`),
/// and of a letter that is no escape at all (`\q`), which rakudo words alike.
// Cost: O(n), n = length of the message.
pub fn make_char_escape_error(error: &CharEscapeError, home: EscapeHome) -> RuntimeError {
    let msg = error.message(home);
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    let ex = Value::make_instance(Symbol::intern(error.type_name(home)), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// A backslash directly followed by whitespace (`\ `, `\<tab>`, ...) is an
/// "unspace" — a main-slang construct that is not allowed in a regex; Raku
/// rejects it with X::Syntax::Regex::Unspace. `ch` is the offending whitespace
/// character (exposed as the `.char` attribute).
pub fn make_unspace_error(ch: char) -> RuntimeError {
    let msg = format!(
        "No unspace allowed in regex; if you meant to match the literal character, please enclose in single quotes ('{}') or use a backslashed form like \\x{:02x}",
        ch, ch as u32
    );
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("char".to_string(), Value::str(ch.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Regex::Unspace"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// Detect a missing `+`/`-` operator between parts of a compound character
/// class assertion (e.g. `<[abc] [def]>`, `<:Kata :Hira>`). Ported from the
/// former validator; used only at parse time (`Validate` mode).
pub fn check_missing_class_operator(content: &str) -> Result<(), RuntimeError> {
    let trimmed = content.trim();
    let is_charclass = trimmed.starts_with('[')
        || trimmed.starts_with('+')
        || trimmed.starts_with('-')
        || (trimmed.starts_with(':') && trimmed.chars().nth(1).is_some_and(|c| c.is_uppercase()));
    if !is_charclass {
        return Ok(());
    }
    // Simple bracket classes without multiple parts don't need operator checking.
    if trimmed.starts_with('[') && !trimmed.contains("] ") && !trimmed.contains("]+") {
        return Ok(());
    }
    let missing = || RuntimeError::new("Missing + or - in character class expression");
    let mut remaining = trimmed;
    let mut had_part = false;
    while !remaining.is_empty() {
        let first = remaining.chars().next().unwrap();
        if first == '+' || first == '-' {
            remaining = remaining[1..].trim_start();
            had_part = false;
        } else if first == '[' {
            if had_part {
                return Err(missing());
            }
            remaining = &remaining[1..];
            let mut chars = remaining.chars();
            while let Some(c) = chars.next() {
                if c == '\\' {
                    // `\x[2B]`, `\c[NAME]`, `\o[53]`: the bracket belongs to the escape.
                    let escape = chars.next();
                    if matches!(escape, Some('x' | 'X' | 'o' | 'O' | 'c' | 'C'))
                        && chars.as_str().starts_with('[')
                    {
                        for inner in chars.by_ref() {
                            if inner == ']' {
                                break;
                            }
                        }
                    }
                } else if c == ']' {
                    break;
                }
            }
            remaining = chars.as_str().trim_start();
            had_part = true;
        } else if first == ':' && remaining.chars().nth(1).is_some_and(|c| c.is_uppercase()) {
            if had_part {
                return Err(missing());
            }
            // A `-` belongs to the property name only when a letter follows
            // (an identifier hyphen); otherwise it is the difference operator,
            // as in `<:Cs-[\n]>` or `<:L-:Lu>`.
            let bytes = remaining.as_bytes();
            let end = remaining
                .char_indices()
                .find(|&(i, c)| {
                    !(c.is_alphanumeric()
                        || c == ':'
                        || c == '_'
                        || (c == '-' && bytes.get(i + 1).is_some_and(u8::is_ascii_alphabetic)))
                })
                .map_or(remaining.len(), |(i, _)| i);
            remaining = remaining[end..].trim_start();
            had_part = true;
        } else if first.is_alphanumeric() && had_part {
            return Err(missing());
        } else if first.is_alphanumeric() {
            let mut end = 0;
            let mut citer = remaining.chars();
            while let Some(ch) = citer.next() {
                if ch.is_alphanumeric() || ch == '_' {
                    end += ch.len_utf8();
                } else if ch == '-' {
                    let after = citer.as_str().trim_start();
                    if after.starts_with('[') || after.starts_with(':') || after.is_empty() {
                        break;
                    }
                    end += 1;
                } else {
                    break;
                }
            }
            remaining = remaining[end..].trim_start();
            had_part = true;
        } else {
            break;
        }
    }
    Ok(())
}

pub fn make_attribute_regex_error(symbol: &str) -> RuntimeError {
    let msg = crate::regex_source_scan::regex_attribute_error_message(symbol);
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.clone()));
    attrs.insert("symbol".to_string(), Value::str(symbol.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Attribute::Regex"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}

/// `%name` where it is no separator: a reserved hash at the start of a
/// sequence, and a separator without a quantifier after an atom (`/a%h/`).
// Cost: O(1).
pub fn misplaced_hash_error(at_start: bool) -> RuntimeError {
    if at_start {
        make_hash_reserved_error()
    } else {
        make_missing_quantifier_error("%")
    }
}

/// Whether an assertion (`inner` is the text between `<` and `>`) calls a hash:
/// `%h`, `?%h` or `name=%h`.
// Cost: O(n), n = the characters of `inner`.
pub fn is_hash_assertion(inner: &str) -> bool {
    let called = match inner.split_once('=') {
        Some((alias, called))
            if alias
                .chars()
                .all(|c| c.is_alphanumeric() || "_-'".contains(c)) =>
        {
            called
        }
        _ => inner,
    };
    called.trim_start_matches(['?', '!', '.']).starts_with('%')
}

pub fn make_hash_reserved_error() -> RuntimeError {
    make_reserved_error("The use of hash variables in regexes is reserved")
}

pub fn make_reserved_error(msg: &'static str) -> RuntimeError {
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg.to_string()));
    let ex = Value::make_instance(crate::sym!("X::Syntax::Reserved"), attrs);
    let mut err = RuntimeError::new(msg);
    err.exception = Some(Box::new(ex));
    err
}
