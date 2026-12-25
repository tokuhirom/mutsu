//! The source tree of a regex the unit writes, with what its parse has to say
//! about it: errors of its code blocks, and the worry about a space that
//! matches nothing.

use crate::parser::parse_result::PError;
use crate::parser::primary::span_text;
use crate::regex_tree::RegexTree;

/// The tree of `source`, or `None` when it has none. `source` is the text at
/// unit offset `unit_base`; `at` is the rest of the unit from the regex's
/// opening on. `sigspace` says that whitespace matters already (`m:s/a b/`, a
/// `rule`).
///
/// The regex is refused when a code block of it does not parse.
// Cost: O(n), n = length of `source`, plus the parse of its code blocks.
pub(in crate::parser) fn regex_tree_in_unit(
    source: &str,
    declaration: bool,
    sigspace: bool,
    unit_base: Option<usize>,
    at: &str,
) -> Result<Option<RegexTree>, PError> {
    let parsed = RegexTree::parse_in_unit(source, declaration, sigspace, unit_base);
    // The rest of the unit from `offset` of `source` on.
    let start = crate::parser::primary::fragment_attempts::unit_offset(at);
    let rest_at = |offset: usize| at.get((unit_base? + offset).checked_sub(start?)?..);
    if parsed.tree.is_none()
        && let Some((offset, failure)) = parsed.code_error
    {
        let mut error = PError::from_runtime(failure);
        error.remaining_len = Some(rest_at(offset).unwrap_or(at).len());
        return Err(error);
    }
    if !parsed.spaces.is_empty() && !crate::parser::stmt::simple::worries_suppressed() {
        for offset in parsed.spaces {
            if let Some(rest) = rest_at(offset) {
                worry_space(rest);
            }
        }
    }
    Ok(parsed.tree)
}

/// The worry about the space `rest` starts with, between two literal
/// characters of a regex where whitespace matches nothing.
// Cost: O(l), l = length of the line.
fn worry_space(rest: &str) {
    let at = crate::parser::primary::source_span(rest, rest).from;
    crate::parser::add_parse_worry(
        "Space is not significant here; please use quotes or :s (:sigspace)\n    \
         modifier (or, to suppress this warning, omit the space, or otherwise\n    \
         change the spacing)."
            .to_string(),
        crate::parser::primary::current_line_number(rest),
        span_text::here_pointer(at),
    );
}
