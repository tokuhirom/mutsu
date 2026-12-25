//! The worry rakudo reports for a trait written twice on one declaration
//! (`my $x is default(1) is default(2)`, `has $.x is rw is rw`): the later one
//! wins, which is rarely what was meant (#23084).

use crate::parser::parse_result::PError;

/// Report `is TRAIT` as a duplicate on the name that `declared` starts with.
// Cost: O(l), l = the length of the line the name is on.
pub(in crate::parser) fn warn(trait_name: &str, declared: &str) {
    if crate::parser::stmt::simple::fatal_pragma() {
        // `use fatal` makes an error of the worry (`parser::fatal_worries`).
        crate::parser::soft_sorry::push(
            PError::comp_adhoc(format!("Duplicate 'is {trait_name}' trait")),
            declared.len(),
        );
        return;
    }
    let at = crate::parser::primary::source_span(declared, declared).from;
    crate::parser::add_parse_worry(
        format!("Duplicate 'is {trait_name}' trait"),
        crate::parser::primary::current_line_number(declared),
        crate::parser::primary::span_text::here_pointer(at),
    );
}

/// [`warn`] for the variable `name` (`a` for `$a`, else with its sigil) of the
/// parenthesized declaration `group`.
// Cost: O(n), n = the length of `group`.
pub(super) fn warn_in_group(trait_name: &str, group: &str, name: &str) {
    let written = match name.starts_with(['@', '%', '&']) {
        true => name.to_string(),
        false => format!("${name}"),
    };
    let at = group.match_indices(&written).find_map(|(at, _)| {
        let after = &group[at + written.len()..];
        (!after.starts_with(crate::parser::helpers::is_raku_identifier_continue)).then_some(at)
    });
    warn(trait_name, &group[at.unwrap_or(0)..]);
}
