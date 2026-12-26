//! The error for a control statement whose block is missing: a plain
//! `X::Syntax::Missing`, or, when an expression in front took the block for
//! itself, an `X::Comp::Group` that names what took it.

use super::*;
use crate::ast::compile_error::{CompileError, ErrAttr};

/// Who took the block a control statement needs: rakudo's `$*BORG`.
pub(super) enum Gobbler {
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
    Err(missing_block_error(gobbler, next))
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
pub(super) fn missing_block_error(gobbler: Option<Gobbler>, rest: &str) -> PError {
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
                Some(missing(&claimed)),
                vec![sorrow],
                vec![],
            );
            PError::fatal_with_exception(format!("X::Comp::Group: {message}"), Box::new(group))
        }
    };
    err.remaining_len = Some(rest.len());
    err
}
