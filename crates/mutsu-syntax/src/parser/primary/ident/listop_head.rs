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
