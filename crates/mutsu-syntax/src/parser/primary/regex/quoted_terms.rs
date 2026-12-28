//! The compile errors of the interpolating text inside a regex or behind one:
//! its `"…"` terms and the replacement of a substitution.

use crate::ast::parse_failure::ParseFailure;
use crate::parser::parse_result::PError;
use crate::parser::primary::quote_adverbs::{QuoteFlags, process_content_with_flags};
use crate::regex_qq_atoms::atom_bodies;

/// The compile error of a `"…"` term of a rule body, as in a string.
// Cost: O(n), n = length of `pattern`.
pub(super) fn check_quoted_terms(pattern: &str) -> Result<(), ParseFailure> {
    if !may_hold_refused_term(pattern) {
        return Ok(());
    }
    atom_bodies(pattern)
        .into_iter()
        .map(|body| &pattern[body])
        .filter(|body| may_interpolate(body))
        .try_for_each(|body| crate::parser::interpolate_qq_content(body).map(|_| ()))
}

/// [`check_quoted_terms`] for the pattern `written`, with which `text`, the rest
/// of the source, starts.
// Cost: O(n), n = length of `written`.
pub(super) fn refuse_quoted_terms(written: &str, text: &str) -> Result<(), PError> {
    if !may_hold_refused_term(written) {
        return Ok(());
    }
    atom_bodies(written)
        .into_iter()
        .try_for_each(|body| refuse_interpolated(&written[body.clone()], &text[body.start..]))
}

/// The compile error in `content`, text that interpolates and with which `text`,
/// the rest of the source, starts.
// Cost: O(n), n = length of `content`.
pub(super) fn refuse_interpolated(content: &str, text: &str) -> Result<(), PError> {
    if !may_interpolate(content) {
        return Ok(());
    }
    match process_content_with_flags(content, &QuoteFlags::qq_double()) {
        Err(mut error) if error.is_fatal() => {
            // The place is one in `content`.
            let read = content.len() - error.remaining_len.unwrap_or(0).min(content.len());
            error.remaining_len = Some(text.len() - read);
            Err(error)
        }
        _ => Ok(()),
    }
}

/// Whether `pattern` can hold a `"…"` term with a variable or a call in it.
// Cost: O(n), n = length of `pattern`.
fn may_hold_refused_term(pattern: &str) -> bool {
    pattern.contains(crate::regex_qq_atoms::is_dq_opener) && may_interpolate(pattern)
}

/// Whether `text` holds a sigil.
// Cost: O(n), n = length of `text`.
fn may_interpolate(text: &str) -> bool {
    text.contains(['$', '@', '%', '&'])
}
