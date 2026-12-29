//! The error for a control statement whose block is missing: a plain
//! `X::Syntax::Missing`, or, when an expression in front took the block for
//! itself, an `X::Comp::Group` that names what took it.

use super::*;
use crate::ast::compile_error::{CompileError, ErrAttr};

/// Who took the block a control statement needs: rakudo's `$*BORG`.
pub(in crate::parser) enum Gobbler {
    /// The header's expression: `for 1, 2, { }`.
    Expression,
    /// A routine called without parentheses: `if say { }`.
    Function(String),
    /// A name declared nowhere, which rakudo takes for a routine: `if foo { }`.
    Undeclared(String),
}

/// Whether an undeclared `name` may stand for a class that is not there:
/// `Foo`, `foo::bar`, but not `DEBUG`. It is rakudo's test, down to ASCII.
// Cost: O(n), n = length of the name.
fn may_name_type(name: &str) -> bool {
    let tail = name.trim_start_matches(|c: char| c.is_ascii_uppercase());
    tail.len() < name.len() && tail.starts_with(|c: char| c.is_ascii_lowercase())
        || name.contains("::")
}

/// The block of a statement whose header ends in a subscript, `if foo{ }`.
const SUBSCRIPT_BLOCK: &str =
    "Missing block (whitespace needed before curlies taken as a hash subscript?)";

/// The `X::Syntax::Missing` of a block with its `message`.
// Cost: O(n), n = length of `message`.
fn missing_block(message: &str) -> PError {
    let attrs = [
        ("what", ErrAttr::str("block".to_string())),
        ("message", ErrAttr::str(message.to_string())),
    ];
    let exception = CompileError::make_exception("X::Syntax::Missing", &attrs);
    PError::fatal_with_exception(message.to_string(), Box::new(exception))
}

/// Require that the block of a control statement follows `header`, the
/// expression parsed from `input` up to `rest`.
// Cost: O(w), w = white space after the header.
pub(super) fn require_block(input: &str, header: &Expr, rest: &str) -> Result<(), PError> {
    let (next, _) = ws(rest)?;
    if next.starts_with('{') || next.starts_with("->") || next.starts_with("<->") {
        return Ok(());
    }
    // The block-term parsers record where the last one ended.
    let undeclared = crate::parser::primary::ident::unknown_name::claimant(input, rest);
    let gobbler = match undeclared {
        Some(name) => Some(Gobbler::Undeclared(name.to_string())),
        None => crate::parser::stmt_ending_brace::block_term_within(input, rest)
            .then(|| called_by_name(input, header))
            .map(|name| name.map_or(Gobbler::Expression, Gobbler::Function)),
    };
    let at = match gobbler {
        // Rakudo points right behind what took the block.
        Some(_) => &input[input[..input.len() - rest.len()].trim_end().len()..],
        None => next,
    };
    // `if foo{ }`
    let subscript = input[..input.len() - next.len()].ends_with('}');
    if gobbler.is_none() && subscript {
        return Err(missing_block(SUBSCRIPT_BLOCK).or_at(next));
    }
    Err(missing_block_error(gobbler, at))
}

/// Refuses a routine literal whose name, at the start of `input`, is followed by
/// a word that starts no trait. A trait follows a name or a signature, so in
/// `sub is rw { }` the name is `is` and its block is missing.
// Cost: O(n), n = length of the name.
pub fn refuse_word_after_routine_name(input: &str) -> Result<(), PError> {
    let Ok((after, name)) = crate::parser::stmt::ident(input) else {
        return Ok(());
    };
    let (next, _) = ws(after)?;
    let trait_word = [
        "is", "does", "will", "of", "returns", "handles", "trusts", "hides",
    ]
    .iter()
    .any(|word| crate::parser::stmt::keyword(word, next).is_some());
    if next.len() == after.len()
        || name.contains(':')
        || trait_word
        || !next.starts_with(char::is_alphabetic)
    {
        return Ok(());
    }
    Err(missing_block_error(None, after))
}

/// The routine `header` calls by name.
// Cost: O(1).
fn called_by_name(input: &str, header: &Expr) -> Option<String> {
    let Expr::Call { name, .. } = header else {
        return None;
    };
    let name = name.resolve();
    input
        .strip_prefix(name.as_str())?
        .starts_with(|c: char| c.is_whitespace() || c == '(')
        .then_some(name)
}

/// The error for a missing block at `rest`, which `gobbler` took, if any.
// Cost: O(1).
pub(in crate::parser) fn missing_block_error(gobbler: Option<Gobbler>, rest: &str) -> PError {
    let missing = |message: &str| {
        CompileError::make_exception(
            "X::Syntax::Missing",
            &[
                ("what", ErrAttr::str("block".to_string())),
                ("message", ErrAttr::str(message.to_string())),
            ],
        )
    };
    let mut err = match gobbler {
        None => PError::fatal_with_exception(
            MISSING_BLOCK.to_string(),
            Box::new(missing("Missing block")),
        ),
        Some(gobbler) => {
            let hint = match &gobbler {
                Gobbler::Function(name) | Gobbler::Undeclared(name) if may_name_type(name) => {
                    " (or perhaps it's a class that's not declared or available in this scope?)"
                }
                _ => "",
            };
            let (needs, claimed, what) = match gobbler {
                Gobbler::Expression => (
                    "Expression needs parens to avoid gobbling block".to_string(),
                    "Missing block (apparently claimed by expression)".to_string(),
                    None,
                ),
                Gobbler::Function(name) | Gobbler::Undeclared(name) => (
                    format!("Function '{name}' needs parens to avoid gobbling block{hint}"),
                    format!("Missing block (apparently claimed by '{name}')"),
                    Some(name),
                ),
            };
            // The block is missed where the statement would go on, or right
            // behind what took it when another word follows.
            let next = ws(rest).map_or(rest, |(next, _)| next);
            let ends = next.is_empty() || next.starts_with('}');
            let missed = if ends { next.len() } else { rest.len() };
            let mut attrs = vec![("message", ErrAttr::str(needs.clone()))];
            attrs.extend(what.map(|name| ("what", ErrAttr::str(name))));
            let sorrow = CompileError::make_exception("X::Syntax::BlockGobbled", &attrs);
            let message = format!("{needs}\n{claimed}");
            let group = CompileError::make_comp_group(
                message.clone(),
                Some(missing(&claimed).ahead_of_end(missed)),
                vec![sorrow.ahead_of_end(rest.len())],
                vec![],
            );
            PError::fatal_with_exception(format!("X::Comp::Group: {message}"), Box::new(group))
        }
    };
    err.remaining_len = Some(rest.len());
    err
}
