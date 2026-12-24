//! `|@a`, `\$x`, `|($a, $b)`: a capture or raw marker written directly before
//! a sigil or a sub-signature, which Rakudo refuses as obsolete.

use crate::parser::parse_result::PError;

/// Refuse `param`, which starts with `|` or `\`, when a sigil or a bracket
/// follows the marker with no space between them. The error is placed at the end
/// of the parameter.
// Cost: O(k), k = length of the refused parameter.
pub(in crate::parser::stmt) fn refuse_marked_sigil(param: &str) -> Result<(), PError> {
    let Some(after) = param.strip_prefix(['|', '\\']) else {
        return Ok(());
    };
    let refused = match after.chars().next() {
        Some('$' | '@' | '%' | '&') => match crate::parser::stmt::ident(&after[1..]) {
            Ok((rest, _)) => &after[..after.len() - rest.len()],
            Err(_) => return Ok(()),
        },
        Some(open @ ('(' | '[')) => {
            let close = if open == '(' { ')' } else { ']' };
            match bracketed(after, open, close) {
                Some(text) => text,
                None => return Ok(()),
            }
        }
        _ => return Ok(()),
    };
    let mut err = PError::comp_adhoc(format!(
        "Obsolete use of | or \\ with sigil on param {refused}"
    ));
    // Rakudo points just behind the parameter.
    err.remaining_len = Some(after.len() - refused.len());
    Err(err)
}

/// The bracketed text `input` starts with, brackets included.
// Cost: O(k), k = length of that text.
fn bracketed(input: &str, open: char, close: char) -> Option<&str> {
    let mut depth = 0usize;
    for (at, c) in input.char_indices() {
        if c == open {
            depth += 1;
        } else if c == close {
            depth -= 1;
            if depth == 0 {
                return Some(&input[..at + c.len_utf8()]);
            }
        }
    }
    None
}
