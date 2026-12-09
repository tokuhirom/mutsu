//! Whether `no strict` is in effect where the parser stands, for a parse-time
//! `BEGIN` (ADR-20414 B1).
//!
//! Under `no strict` an undeclared variable is the current package's `our`
//! variable, which rakudo auto-declares where it is first used. A `BEGIN` that
//! writes one may run when the parser reaches it, as long as the pragma is in
//! effect at its position. That position is the innermost scope whose
//! finished statements hold a `no strict` or a `use strict`.

use super::*;

/// Record what `stmt`, a statement the parser just finished in the current
/// scope, does to `strict`: `no strict` turns it off for the rest of the
/// scope, `use strict` turns it back on.
// Cost: O(1).
pub(super) fn note_strict_pragma(stmt: &Stmt) {
    let off = match stmt {
        Stmt::No { module, arg: None } if module == "strict" => true,
        Stmt::Use {
            module,
            condition: None,
            ..
        } if module == "strict" => false,
        _ => return,
    };
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            scope.begin_scope_vars.strict_off = Some(off);
        }
    });
}

/// Whether an undeclared variable is a package variable at the parser's
/// position: a `no strict` in this scope or an enclosing one, with no later
/// `use strict` in between.
// Cost: O(d), d = depth of the open scopes.
pub(in crate::parser) fn no_strict_in_effect() -> bool {
    SCOPES.with(|scopes| {
        scopes
            .borrow()
            .iter()
            .rev()
            .find_map(|scope| scope.begin_scope_vars.strict_off)
            .unwrap_or(false)
    })
}
