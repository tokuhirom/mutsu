//! The `will complain BLOCK` clause of a declaration
//! (`use experimental :will-complain`, [`crate::ast::will_complain`]).

use super::{ident, keyword};
use crate::ast::Expr;
use crate::ast::routine_trait::{self, RoutineTrait};
use crate::ast::will_complain::COMPLAIN;
use crate::parser::helpers::{ws, ws1};
use crate::parser::parse_result::{PError, PResult};

/// The clause at `input`, with the text after it and any space behind it;
/// `None` when no `will complain` starts there. `what` names the kind of
/// declaration (`"a subset"`) for the error without the pragma.
// Cost: O(n), n = length of the clause.
pub(in crate::parser) fn clause<'a>(
    input: &'a str,
    what: &str,
) -> Result<Option<(&'a str, Expr)>, PError> {
    let Some(r) = after_name(input) else {
        return Ok(None);
    };
    if !super::simple::experimental_will_complain_enabled() {
        return Err(PError::fatal_at(
            format!(
                "Can't use unknown trait 'will' -> 'complain' in {what} declaration.\n\
                 Did you forget 'use experimental :will-complain'?"
            ),
            input,
        ));
    }
    let (r, _) = ws(r)?;
    let (r, block) = if r.starts_with('{') {
        trait_block(r)?
    } else if r.starts_with("->") {
        crate::parser::primary::arrow_lambda_pub(r)?
    } else {
        return Err(PError::fatal_at("Missing block".to_string(), r));
    };
    let (r, _) = ws(r)?;
    Ok(Some((r, block)))
}

/// The [`clause`] of a package header: recorded among the `written` traits, and
/// in `custom` for a package that is a type. The text after it.
// Cost: O(n), n = length of the clause.
pub(in crate::parser) fn header_clause<'a>(
    input: &'a str,
    what: &str,
    written: &mut Vec<RoutineTrait>,
    custom: Option<&mut Vec<(String, Option<Expr>)>>,
) -> Result<Option<&'a str>, PError> {
    let Some((r, block)) = clause(input, what)? else {
        return Ok(None);
    };
    if let Some(custom) = custom {
        custom.push(routine_trait::will_entry(COMPLAIN, block.clone()));
    }
    written.push(RoutineTrait::Will {
        phase: COMPLAIN.to_string(),
        block,
    });
    Ok(Some(r))
}

/// The block of a `will` trait at `input`: an empty `{ }` is a block there, not
/// a hash.
// Cost: O(n), n = length of the block.
pub(in crate::parser) fn trait_block(input: &str) -> PResult<'_, Expr> {
    let is_empty = input
        .strip_prefix('{')
        .is_some_and(|inner| inner.trim_start().starts_with('}'));
    if !is_empty {
        return crate::parser::primary::misc::block_or_hash_expr(input);
    }
    let (rest, body) = super::block(input)?;
    let block = Expr::AnonSub {
        body,
        is_rw: false,
        is_raw: false,
        is_block: true,
        doc: Default::default(),
    };
    Ok((rest, block))
}

/// The error for a `will complain` on a declaration that takes none (a role, a
/// routine), when one starts at `input`.
// Cost: O(1).
pub(in crate::parser) fn refuse(input: &str, what: &str, name: &str) -> Result<(), PError> {
    if after_name(input).is_some() && super::simple::experimental_will_complain_enabled() {
        return Err(PError::fatal_at(
            format!("Cannot use 'will complain' on {what} '{name}'."),
            input,
        ));
    }
    Ok(())
}

/// [`refuse`] for a routine whose `traits` were read already.
// Cost: O(t), t = traits.
pub(in crate::parser) fn refuse_routine(
    traits: &[(String, Option<Expr>)],
    what: &str,
    name: &str,
    at: &str,
) -> Result<(), PError> {
    if super::simple::experimental_will_complain_enabled()
        && traits
            .iter()
            .any(|(entry, _)| crate::ast::will_complain::is_entry(entry))
    {
        return Err(PError::fatal_at(
            format!("Cannot use 'will complain' on {what} '{name}'."),
            at,
        ));
    }
    Ok(())
}

/// The text behind `will complain` at `input`.
// Cost: O(1).
fn after_name(input: &str) -> Option<&str> {
    let (r, _) = ws1(keyword("will", input)?).ok()?;
    let (r, name) = ident(r).ok()?;
    (name == COMPLAIN).then_some(r)
}
