//! The `our` routines a parse knows by their package-qualified name.
//!
//! `module M { our sub f { } }` installs `&f` in the stash of `M`, so
//! `M::f` names a routine wherever the package is visible: later in the file,
//! and in every file that loaded the module. rakudo reads any name that is no
//! known term as a listop. This parser cannot, because a qualified name of a
//! package it has not seen may be a constant, so it keeps the qualified names
//! it has seen declared, and a call of one takes its arguments like a call of
//! a routine declared in the scope.
//!
//! A name is known from its declaration on: a call written before it, or in
//! the routine's own body, is read by the rules for an unknown name.

use super::SCOPES;
use crate::ast::{Stmt, SubScope};

/// Record `name`, a package-qualified name, as a routine. The outermost
/// scope holds it: a package's stash outlives the block the declaration
/// stands in.
// Cost: O(|name|).
pub(super) fn register_qualified_routine(name: &str) {
    SCOPES.with(|s| {
        if let Some(outermost) = s.borrow_mut().first_mut() {
            outermost.qualified_routines.insert(name.to_string());
        }
    });
}

/// Record the routine `stmt` declares under its qualified name, when it is an
/// `our` routine with a plain name inside a package.
// Cost: O(d + |name|), d = enclosing package depth.
pub(in crate::parser) fn note_our_routine(stmt: &Stmt) {
    let name = match stmt {
        Stmt::SubDecl {
            name,
            scope: SubScope::Our,
            ..
        }
        | Stmt::ProtoDecl {
            name, is_our: true, ..
        } => name.resolve(),
        _ => return,
    };
    // An operator (`infix:<+>`) is never called by a qualified name, and a
    // name written qualified is not composed with the package it stands in.
    if name.is_empty() || name.contains(':') {
        return;
    }
    if let Some(package) = enclosing_package() {
        register_qualified_routine(&format!("{package}::{name}"));
    }
}

/// The full name of the package a statement at the parse position stands in:
/// the unit's `unit` declaration and the package blocks inside it.
// Cost: O(d), d = enclosing package depth.
fn enclosing_package() -> Option<String> {
    let unit = super::UNIT_PACKAGE.with(|p| p.borrow().clone());
    match unit {
        Some(unit) if super::in_package_body() => {
            Some(format!("{unit}::{}", super::statement_package()?))
        }
        unit => unit.or_else(super::statement_package),
    }
}

/// Whether `name` is the qualified name of an `our` routine this parse saw
/// declared, here or in a module it loaded.
// Cost: O(|name|).
pub(in crate::parser) fn is_qualified_routine(name: &str) -> bool {
    SCOPES.with(|s| {
        s.borrow()
            .first()
            .is_some_and(|scope| scope.qualified_routines.contains(name))
    })
}

/// The qualified routines the parse that is ending knows, its own and those
/// of the modules it loaded: what a module scan hands to its importers.
// Cost: O(q), q = qualified routines known.
pub(super) fn known_qualified_routines() -> Vec<String> {
    SCOPES.with(|s| {
        let mut names: Vec<String> = s
            .borrow()
            .first()
            .map(|scope| scope.qualified_routines.iter().cloned().collect())
            .unwrap_or_default();
        names.sort_unstable();
        names
    })
}
