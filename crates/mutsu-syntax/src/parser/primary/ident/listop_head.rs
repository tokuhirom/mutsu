//! Which undeclared names take what follows them as arguments.
//!
//! In rakudo every name that is not a known term is a call that takes
//! arguments when whitespace follows it, whatever the argument starts with
//! (`foo <a b>`, `foo *`, `foo -> { }`). This parser may meet a constant or an
//! enum value of a module it has not loaded, so it needs a reason to read the
//! name as a routine: the unit declares one further down, or the core setting
//! has it (#23182).

use crate::parser::helpers::{is_raku_identifier_continue, is_raku_identifier_start};
use std::collections::HashSet;

/// Whether `name`, followed by whitespace, takes arguments although no routine
/// of that name is declared yet.
// Cost: O(log n) over the core names, O(u) once per unit, u = its text.
pub(super) fn is_undeclared_listop(name: &str) -> bool {
    use crate::parser::stmt::simple;
    if simple::is_user_declared_value_term(name)
        || simple::is_user_declared_type(name)
        || simple::is_user_declared_enum_value(name)
    {
        return false;
    }
    crate::core_routine_names::is_core_routine(name)
        || crate::parser::primary::unit_declares_routine(name)
}

/// Whether `name`, which nothing declares, is a call with the block at `rest`
/// for its argument (`my $x = foo { 2 }`): no term takes a block.
// Cost: as `is_undeclared_listop`.
pub(super) fn is_unknown_name_with_block(name: &str, rest: &str) -> bool {
    use crate::parser::stmt::simple;
    rest.starts_with('{')
        && name.starts_with(|c: char| c.is_lowercase())
        && !super::predicates::is_term_keyword(name)
        && !super::predicates::is_infix_word_op(name)
        && !simple::is_user_declared_value_term(name)
        && !simple::is_user_declared_type(name)
        && !simple::is_user_declared_enum_value(name)
}

/// Whether `before`, the text up to some place, ends with the name of a routine
/// and white space, so that its arguments start there.
// Cost: O(w), w = length of the name and the space, plus O(s), s = the open
// scopes.
pub(in crate::parser::primary) fn ends_before_arguments(before: &str) -> bool {
    let head = before.trim_end_matches([' ', '\t']);
    if head.len() == before.len() {
        return false;
    }
    let start = head
        .char_indices()
        .rev()
        .take_while(|&(_, c)| is_raku_identifier_continue(c) || c == '-')
        .last()
        .map_or(head.len(), |(at, _)| at);
    let (ahead, name) = head.split_at(start);
    // A variable, a method or a part of a longer name is no routine.
    if !name.starts_with(is_raku_identifier_start)
        || ahead.ends_with(|c: char| "$@%&.:!?*^<'\"\\-/".contains(c))
        || super::predicates::is_term_keyword(name)
        || super::predicates::is_infix_word_op(name)
        || crate::core_type_names::contains(name)
    {
        return false;
    }
    is_routine(name)
}

/// Whether `name` is a routine: of the core setting, or declared in this unit,
/// before or after the place being parsed.
// Cost: as [`is_undeclared_listop`].
pub(in crate::parser) fn is_routine(name: &str) -> bool {
    use crate::parser::stmt::simple;
    is_undeclared_listop(name)
        || simple::is_user_declared_sub(name) && !simple::is_user_declared_value_term(name)
}

/// The names that follow `sub`, `multi` or `proto` in `text`. A name in a
/// comment or a string is taken too: it only lets a call be read where the
/// text would otherwise not parse.
// Cost: O(n), n = the text's length.
pub(in crate::parser::primary) fn declared_routine_names(text: &str) -> HashSet<String> {
    let mut names = HashSet::new();
    for declarator in ["sub", "multi", "proto"] {
        for (at, _) in text.match_indices(declarator) {
            if text[..at].ends_with(is_raku_identifier_continue) {
                continue;
            }
            let after = &text[at + declarator.len()..];
            let name = after.trim_start();
            if name.len() == after.len() || !name.starts_with(is_raku_identifier_start) {
                continue;
            }
            if let Ok((_, name)) = crate::parser::stmt::ident_pub(name)
                && !matches!(name.as_str(), "sub" | "method" | "submethod")
            {
                names.insert(name);
            }
        }
    }
    names
}
