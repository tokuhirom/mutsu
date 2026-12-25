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

/// The traits of a routine or a parameter that rakudo reports when they are
/// repeated; the rest, a user's own among them, may be written again.
const ONCE_TRAITS: &[&str] = &[
    "tighter", "looser", "equiv", "rw", "default", "readonly", "raw", "assoc", "pure", "export",
    "item",
];

/// [`warn`] for each repeated `is` trait of the routine or the parameter that
/// `declared` starts with, whose trait names are `names`.
// Cost: O(n * n), n = number of traits.
pub(in crate::parser) fn warn_repeated<'a>(names: impl Iterator<Item = &'a str>, declared: &str) {
    let mut seen: Vec<&str> = Vec::new();
    for name in names.filter(|name| ONCE_TRAITS.contains(name)) {
        if seen.contains(&name) {
            warn(name, declared);
        } else {
            seen.push(name);
        }
    }
}

/// [`warn_repeated`] for a routine's traits.
// Cost: as `warn_repeated`.
pub(in crate::parser) fn warn_repeated_routine(
    traits: &[crate::ast::routine_trait::RoutineTrait],
    declared: &str,
) {
    let names = traits.iter().filter_map(|t| match t {
        crate::ast::routine_trait::RoutineTrait::Is { name, .. } => Some(name.as_str()),
        _ => None,
    });
    warn_repeated(names, declared);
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
