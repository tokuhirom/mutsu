//! The compile errors an interpolated term raises.
//!
//! The scanners of an interpolated chain answer an expression and the text left
//! over, with "no match" meaning literal text, so a refusal has no place in
//! their results. They file it here, and [`interpolate_var`], which every
//! string parser reads a term through, hands it back.

use super::helpers::non_variable_dollar_perror;
use super::interp_var::try_interpolate_var;
use crate::ast::Expr;
use crate::parser::parse_result::PError;
use std::cell::RefCell;

thread_local! {
    static REFUSED: RefCell<Option<PError>> = const { RefCell::new(None) };
}

/// File the refusal of the term being read. The first one stands.
// Cost: O(1).
pub(super) fn refuse(error: PError) {
    REFUSED.with_borrow_mut(|slot| {
        slot.get_or_insert(error);
    });
}

/// File rakudo's "Two terms in a row" when `leftover`, the text after the
/// expression of a subscript or a `$( … )`, is another term.
// Cost: O(n), n = the leading whitespace.
pub(super) fn refuse_second_term(leftover: &str) {
    let leftover = leftover.trim_start();
    if leftover.starts_with(|c: char| c.is_alphanumeric() || matches!(c, '$' | '@' | '\'' | '"')) {
        refuse(PError::fatal(
            "X::Syntax::Confused: Two terms in a row".to_string(),
        ));
    }
}

/// File the failure to read the subscript `text` starts with: its own compile
/// error if the expression in it has one, else that no closer was found.
// Cost: O(1).
pub(super) fn refuse_subscript(error: PError, text: &str) {
    refuse(if error.is_fatal() {
        error
    } else {
        let goal = if text.starts_with('[') { "']'" } else { "'}'" };
        crate::parser::primary::container::fail_goal_error_at("subscript", goal, Some(text))
    });
}

/// [`try_interpolate_var`], with the compile error of a term rakudo refuses.
// Cost: that of `try_interpolate_var`.
pub fn interpolate_var<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Result<Option<&'a str>, PError> {
    let outer = REFUSED.take();
    let read = try_interpolate_var(rest, parts, current);
    match REFUSED.replace(outer) {
        Some(error) => Err(error),
        // A `$` that names no variable has to be escaped.
        None if read.is_none() && rest.starts_with('$') => Err(non_variable_dollar_perror()),
        None => Ok(read),
    }
}
