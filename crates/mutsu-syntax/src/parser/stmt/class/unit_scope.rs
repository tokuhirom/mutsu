//! `unit` declarations: whether one takes a block, and the error of one that
//! comes after another declaration.

use crate::parser::parse_result::PError;
use crate::parser::stmt::keyword;

/// Whether the package declaration after `unit` at the start of `input` is
/// written with a block (`unit module A { }`): `unit` then scopes the package
/// as `our` does.
// Cost: O(n), n = length of the declaration's header.
pub(in crate::parser::stmt) fn unit_takes_block(input: &str) -> bool {
    let Some(header) = keyword("unit", input) else {
        return false;
    };
    let mut closers: Vec<char> = Vec::new();
    let mut chars = header.chars();
    while let Some(c) = chars.next() {
        match (closers.last(), c) {
            (_, '\\') => {
                chars.next();
            }
            (Some(closer), c) if *closer == c => {
                closers.pop();
            }
            (Some('"' | '\''), _) => {}
            (_, '(') => closers.push(')'),
            (_, '[') => closers.push(']'),
            (_, '<') => closers.push('>'),
            (_, '\u{ab}') => closers.push('\u{bb}'),
            (_, '"') => closers.push('"'),
            (Some(_), '{') => closers.push('}'),
            (None, '{') => return true,
            (None, ';') => return false,
            (None, '#') => {
                chars.by_ref().find(|c| *c == '\n');
            }
            _ => {}
        }
    }
    false
}

/// `X::UnitScope::TooLate`: the `unit` declaration of a `what` that comes after
/// another declaration, or in a package. `after` is the text after its `;`.
// Cost: O(w), w = white space at `after`.
pub(super) fn too_late(what: &str, after: &str) -> PError {
    too_late_at(what, place_after_header(after))
}

// Cost: O(1).
fn too_late_at(what: &str, at: &str) -> PError {
    let message =
        format!("Too late for unit-scoped {what} definition;\nPlease use the block form.");
    let mut error = PError::raw_with_what(
        message.clone(),
        Some(at.len()),
        "X::UnitScope::TooLate",
        what,
    );
    match error.exception.take() {
        Some(exception) => PError::fatal_with_exception_at(message, exception, at),
        None => error,
    }
}

/// [`too_late`] for a `MAIN` whose text runs from `input` up to `rest`.
// Cost: O(w), w = white space before `rest`.
pub(in crate::parser::stmt) fn unit_sub_too_late(input: &str, rest: &str) -> PError {
    let read = input[..input.len() - rest.len()].trim_end();
    too_late_at("sub", &input[read.len()..])
}

/// Where rakudo reports an error of a declaration that a `;` ends, `after`
/// being the text after it: there, and at the end of a block or of the unit
/// after the white space too.
// Cost: O(w), w = white space at `after`.
pub(super) fn place_after_header(after: &str) -> &str {
    let next = after.trim_start();
    if next.is_empty() || next.starts_with('}') {
        next
    } else {
        after
    }
}
