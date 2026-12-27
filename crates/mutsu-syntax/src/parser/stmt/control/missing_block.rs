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
    let gobbler = crate::parser::stmt_ending_brace::block_term_within(input, rest)
        .then(|| called_by_name(input, header))
        .map(|name| name.map_or(Gobbler::Expression, Gobbler::Function));
    let at = match gobbler {
        // Rakudo points right behind what took the block.
        Some(_) => &input[input[..input.len() - rest.len()].trim_end().len()..],
        None => next,
    };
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
            let (needs, claimed, what) = match gobbler {
                Gobbler::Expression => (
                    "Expression needs parens to avoid gobbling block".to_string(),
                    "Missing block (apparently claimed by expression)".to_string(),
                    None,
                ),
                Gobbler::Function(name) => (
                    format!("Function '{name}' needs parens to avoid gobbling block"),
                    format!("Missing block (apparently claimed by '{name}')"),
                    Some(name),
                ),
            };
            let mut attrs = vec![("message", ErrAttr::str(needs.clone()))];
            attrs.extend(what.map(|name| ("what", ErrAttr::str(name))));
            let sorrow = CompileError::make_exception("X::Syntax::BlockGobbled", &attrs);
            let message = format!("{needs}\n{claimed}");
            let group = CompileError::make_comp_group(
                message.clone(),
                Some(missing(&claimed).ahead_of_end(rest.len())),
                vec![sorrow.ahead_of_end(rest.len())],
                vec![],
            );
            PError::fatal_with_exception(format!("X::Comp::Group: {message}"), Box::new(group))
        }
    };
    err.remaining_len = Some(rest.len());
    err
}
