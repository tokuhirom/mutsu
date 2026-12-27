//! The compile errors an interpolated term raises.
//!
//! The scanners of an interpolated chain answer an expression and the text left
//! over, with "no match" meaning literal text, so a refusal has no place in
//! their results. They file it here, and [`interpolate_var`], which every
//! string parser reads a term through, hands it back.

use super::helpers::non_variable_dollar_perror;
use super::interp_var::{split_interp_var_name, try_interpolate_var};
use crate::ast::Expr;
use crate::parser::expr::arrow_postfix_error;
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

/// File what is wrong in the brackets that `text` starts with (`(1 +)`,
/// `(1 2)`), and answer whether something is.
// Cost: O(n), n = length of the text up to the mistake.
pub(super) fn refuse_brackets(text: &str) -> bool {
    let error = text
        .strip_prefix(['(', '[', '{'])
        .and_then(crate::parser::broken_list::error_in);
    let wrong = error.is_some();
    if let Some(error) = error {
        refuse(error);
    }
    wrong
}

/// File the failure to read the subscript `text` starts with: its own compile
/// error if the expression in it has one, else that no closer was found.
// Cost: O(1).
pub(super) fn refuse_subscript(error: PError, text: &str) {
    refuse(if error.is_fatal() {
        error
    } else if refuse_brackets(text) {
        return;
    } else {
        let goal = if text.starts_with('[') { "']'" } else { "'}'" };
        crate::parser::primary::container::fail_goal_error_at("subscript", goal, Some(text))
    });
}

/// The error for the subscript `text` starts with, when nothing closes it:
/// `"$x<y"`. The text of a `<<` or `«` one runs on to the end of the source,
/// so rakudo misses the quote's own closer.
// Cost: O(n), n = length of the text up to the closer.
pub(super) fn unclosed_words(text: &str) -> Option<PError> {
    use crate::parser::primary::{container::fail_goal_error, current_line_number};
    let two = [("<<", ">>"), ("«", "»")]
        .into_iter()
        .find_map(|(open, close)| Some((text.strip_prefix(open)?, close)));
    if let Some((words, close)) = two {
        return (!words.contains(close)).then(|| {
            fail_goal_error(
                "double quotes",
                "'\"'",
                current_line_number(text),
                Some(&text[text.len()..]),
            )
        });
    }
    let words = text.strip_prefix('<')?;
    (!words.contains('>')).then(|| {
        let line = current_line_number(text);
        PError::fatal_at(
            crate::parser::unclosed::word_subscript('<', '>', line),
            words,
        )
    })
}

/// [`try_interpolate_var`], with the compile error of a term rakudo refuses.
// Cost: that of `try_interpolate_var`.
pub fn interpolate_var<'a>(
    rest: &'a str,
    parts: &mut Vec<Expr>,
    current: &mut String,
) -> Result<Option<&'a str>, PError> {
    if let Some(error) = crate::parser::primary::var::perl5_var_in_string(rest) {
        return Err(error);
    }
    let outer = REFUSED.take();
    let read = try_interpolate_var(rest, parts, current);
    match REFUSED.replace(outer) {
        Some(error) => Err(error),
        // A `$` that names no variable has to be escaped.
        None if read.is_none() && rest.starts_with('$') => Err(non_variable_dollar_perror()),
        None => match arrow_after_term(rest, read) {
            Some(arrow) => Err(arrow_postfix_error(arrow)),
            None => Ok(read),
        },
    }
}

/// The text from a `->` right after the variable at the start of `rest`, which
/// rakudo reads as Perl 5's dereference. `read` is what follows the
/// interpolated term. A bare `@name`, `%name` or `&name` is literal text, but
/// rakudo has read it as a term by the time it meets the `->`.
// Cost: O(n), n = length of the variable's name.
pub fn arrow_after_term<'a>(rest: &'a str, read: Option<&'a str>) -> Option<&'a str> {
    let after = match read {
        Some(after) => after,
        None => split_interp_var_name(rest.strip_prefix(['@', '%', '&'])?)?.1,
    };
    after.starts_with("->").then_some(after)
}
