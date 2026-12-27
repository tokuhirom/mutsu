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
// Cost: O(w), w = length of the leading words and of a signature after them.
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
    if word == "enum"
        && rest.starts_with(char::is_whitespace)
        && let Err(refused) = super::enum_decl::refuse_variable_name(rest.trim_start())
    {
        return Some(refused);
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
    if !matches!(error, Error::MissingBlock) && (rest.is_empty() || rest.starts_with(';')) {
        let message = format!("Whitespace required after keyword '{word}'");
        return Some(PError::comp_adhoc_at(message, rest));
    }
    let class_like = matches!(word, "class" | "role" | "grammar" | "module" | "package");
    if class_like && rest.trim_start().starts_with(';') {
        let rest = rest.trim_start();
        return crate::parser::stmt::class::require_block(rest, word).err();
    }
    let regex_like = matches!(word, "token" | "regex" | "rule");
    if regex_like && opens_parens(rest) {
        // `token (1) { a }` is an anonymous token with a signature.
        let signature = rest.trim_start_matches([' ', '\t']);
        let after = crate::parser::helpers::skip_balanced_parens(signature).trim_start();
        return (after.is_empty() || after.starts_with(';'))
            .then(|| PError::malformed(word, signature));
    }
    if !starts_no_name(rest) && !(class_like && opens_parens(rest)) {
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

/// Whether an open parenthesis follows a blank: `class (1)`.
// Cost: O(s), s = the white space.
fn opens_parens(rest: &str) -> bool {
    rest.starts_with([' ', '\t']) && rest.trim_start_matches([' ', '\t']).starts_with('(')
}

/// Refuses an `is` that no trait name follows; `after` is the text after it.
// Cost: O(s), s = the white space.
pub(in crate::parser::stmt) fn require_trait_name(after: &str) -> Result<(), PError> {
    if names_something(after) {
        return Ok(());
    }
    Err(PError::comp_adhoc_at("Invalid name".to_string(), after))
}

/// Refuses a `does` that no role follows; `after` is the text after it. The
/// trait takes the name of a role: a declarator there (`my @a does role { }`)
/// is read as one, and names no type.
// Cost: O(s + w), s = the white space, w = length of the word after it.
pub(in crate::parser::stmt) fn require_role_name(after: &str) -> Result<(), PError> {
    if !names_something(after) {
        return Err(PError::malformed("trait", after));
    }
    let name = after.trim_start();
    let length = name
        .find(|c: char| !c.is_alphanumeric() && !matches!(c, '_' | '-' | ':'))
        .unwrap_or(name.len());
    let (word, rest) = name.split_at(length);
    if matches!(word, "role" | "class" | "grammar" | "module" | "package")
        && !crate::parser::stmt::simple::is_user_declared_type(word)
    {
        let message = format!("Invalid typename '{word}'");
        let str_value = crate::ast::compile_error::ErrAttr::str;
        let exception = crate::ast::compile_error::CompileError::make_exception(
            "X::InvalidType",
            &[
                ("message", str_value(message.clone())),
                ("typename", str_value(word.to_string())),
            ],
        );
        return Err(PError::fatal_with_exception_at(
            message,
            Box::new(exception),
            rest,
        ));
    }
    Ok(())
}

/// Whether a name may start after the white space or comment `text` opens with.
// Cost: O(s), s = the white space.
fn names_something(text: &str) -> bool {
    text.trim_start()
        .starts_with(|c: char| c.is_alphabetic() || matches!(c, '_' | ':' | '$' | '#' | '\\'))
}

/// Whether the text after a keyword is white space and a number, a string, a
/// variable or an operator, or nothing at all.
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
            Some('"' | '\'' | '-' | '+' | '*' | '.' | '[') => true,
            Some('$' | '@') => chars.next().is_some_and(|c| c.is_alphabetic() || c == '_'),
            Some(c) => c.is_ascii_digit(),
            None => false,
        }
}
