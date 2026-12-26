//! `class 3 { }`, `token "a" { }`: a declarator with something that cannot be
//! its name. The keyword is no routine to call, so the statement is refused
//! where the name should be (#24595).

use crate::parser::parse_result::PError;
use crate::parser::stmt::lead::statement_lead_word;

/// The words a scoped or multi declaration starts with.
const SCOPES: [&str; 7] = ["my", "our", "unit", "augment", "multi", "proto", "only"];

enum Error {
    Malformed,
    MissingBlock,
    Other(String),
}

/// The refusal of the declaration `input` starts with; `None` where a
/// declaration may follow the keyword.
// Cost: O(w), w = length of the leading words.
pub(in crate::parser::stmt) fn refusal(input: &str) -> Option<PError> {
    let mut word = statement_lead_word(input)?;
    let mut rest = &input[word.len()..];
    let mut scoped = false;
    if SCOPES.contains(&word) {
        let after = rest.trim_start_matches([' ', '\t']);
        let next = statement_lead_word(after)?;
        if is_declarator(next) {
            scoped = true;
            word = next;
            rest = &after[next.len()..];
        }
    }
    let error = match word {
        "class" | "role" | "grammar" | "module" | "package" => {
            Error::Other(format!("Unable to parse {word} definition"))
        }
        "enum" => Error::Other(super::enum_decl::NO_VALUES.to_string()),
        "sub" | "method" | "submethod" => Error::MissingBlock,
        "multi" | "proto" | "only" if !scoped => Error::MissingBlock,
        "subset" | "token" | "regex" | "rule" => Error::Malformed,
        _ => return None,
    };
    if !starts_no_name(rest) {
        return None;
    }
    Some(match error {
        Error::Malformed => PError::malformed(word, rest),
        Error::MissingBlock => {
            PError::fatal_at("X::Syntax::Missing: Missing block".to_string(), rest)
        }
        Error::Other(message) => PError::comp_adhoc_at(message, rest),
    })
}

// Cost: O(1).
fn is_declarator(word: &str) -> bool {
    matches!(
        word,
        "class"
            | "role"
            | "grammar"
            | "module"
            | "package"
            | "enum"
            | "sub"
            | "method"
            | "submethod"
            | "subset"
            | "token"
            | "regex"
            | "rule"
    )
}

/// Whether the text after a keyword is white space and a number, a string or a
/// variable, or nothing at all.
// Cost: O(s), s = the white space.
fn starts_no_name(rest: &str) -> bool {
    if rest.trim_start().is_empty() {
        return true;
    }
    let text = rest.trim_start_matches([' ', '\t']);
    let mut chars = text.chars();
    let first = chars.next();
    text.len() < rest.len()
        && match first {
            Some('"' | '\'') => true,
            Some('$' | '@') => chars.next().is_some_and(|c| c.is_alphabetic() || c == '_'),
            Some(c) => c.is_ascii_digit(),
            None => false,
        }
}
