//! The worries of a `...` where a term goes that looks as if a sequence was
//! meant: `say ...`, `1, ...`.

use crate::parser::primary::{current_line_number, ident, source_span, span_text, unit_text_at};

/// Adds the worry about the `...` at `input`, if there is one; `rest` is what
/// follows it.
// Cost: O(p), p = length of the unit's text before `input`.
pub(super) fn check(input: &str, rest: &str) {
    if crate::parser::stmt::simple::worries_suppressed() {
        return;
    }
    let Some((text, _)) = unit_text_at(input) else {
        return;
    };
    let before = &text[..text.len() - input.len()];
    let message = if before.trim_end_matches([' ', '\t']).ends_with(',') {
        "Comma found before apparent sequence operator; please remove comma (or put parens \
         around the ... call, or use 'fail' instead of ...)"
    } else if ident::listop_head::ends_before_arguments(before) {
        "Apparent sequence operator parsed as stubbed function argument; please supply any \
         missing argument to the function or the sequence (or parenthesize the ... call, or \
         use 'fail' instead of ...)"
    } else {
        return;
    };
    crate::parser::add_parse_worry(
        message.to_string(),
        current_line_number(input),
        span_text::here_pointer(source_span(rest, rest).from),
    );
}
