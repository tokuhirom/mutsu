//! The variables a parse scope declares, for code a slang action compiles at
//! parse time (ADR-19959 §7.2, mechanism A).
//!
//! A block a slang action builds from the unit's code (`.meta-object` on a
//! `RakuAST::Block` or `Sub`) stands in the scope of the production's
//! position: an outer lexical it names is the one an enclosing scope
//! declares, read at call time through that scope's latest frame, as rakudo
//! reads an un-cloned code object's outer lexicals. The parser records each
//! statement-level declaration of a scope by its statement's start offset;
//! that offset names the declaration for the run-time side (the unit's
//! compile publishes the variable's container there, the minted code looks it
//! up there).

use super::*;

/// The sigiled name of a declared variable: a scalar's `VarDecl` name carries
/// no sigil (`my $x` is `x`), the other sigils are written out.
// Cost: O(n), n = length of `name`.
fn sigiled(name: &str) -> String {
    if name.starts_with(['@', '%', '&']) {
        name.to_string()
    } else {
        format!("${name}")
    }
}

/// Record `stmt`, a finished statement of the current scope that starts at
/// `from`, when it declares a lexical variable (`my`/`state`).
// Cost: O(n) for such a declaration, n = length of its name; O(1) otherwise.
pub(in crate::parser) fn note_scope_var_decl(stmt: &Stmt, from: u32) {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        is_our: false,
        is_dynamic: false,
        ..
    } = stmt
    else {
        return;
    };
    SCOPES.with(|scopes| {
        if let Some(scope) = scopes.borrow_mut().last_mut() {
            scope.declared_vars.insert(sigiled(name), from);
        }
    });
}

/// The variables visible at the parse position, by sigiled name, each with
/// the start offset of its declaring statement: the innermost declaration of
/// a name wins.
// Cost: O(v), v = variable declarations of the enclosing scopes.
pub(crate) fn visible_scope_vars() -> HashMap<String, u32> {
    SCOPES.with(|scopes| {
        let mut visible = HashMap::new();
        for scope in scopes.borrow().iter() {
            for (name, from) in &scope.declared_vars {
                visible.insert(name.clone(), *from);
            }
        }
        visible
    })
}
