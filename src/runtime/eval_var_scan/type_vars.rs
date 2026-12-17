//! `$?ROLE` and `$?CLASS` in an `EVAL` snippet (#16099).
//!
//! Both are fixed names of a role or class body (`symbol::wk::role_decl` /
//! `class_decl`). A snippet sees them only where a role or class encloses it
//! lexically: a method, a nested block or sub of one, the type body itself, or
//! a type the snippet declares. A sub that a role's or class's method merely
//! calls does not see its caller's, and rakudo raises `X::Undeclared` at
//! compile time.
use super::*;
use crate::symbol::wk;

impl UndeclaredVars<'_> {
    /// The verdict on `$?ROLE` / `$?CLASS`, or `None` for any other name.
    // Cost: O(d), d = the snippet's scopes.
    pub(super) fn undeclared_type_var(&self, name: &str) -> Option<Option<Undeclared>> {
        let sym = Symbol::lookup(name)?;
        if sym != wk::role_decl() && sym != wk::class_decl() {
            return None;
        }
        // The compunit mode judges only uses before a declaration; these
        // names have none.
        if self.forward.is_some() {
            return Some(None);
        }
        let declared = self.is_declared(name)
            || self.caller_scope_declares(name)
            || self.interp.frame_fixture_value(sym).is_some()
            || self.in_type_body_declaring(sym);
        Some((!declared).then(|| ("$", name.to_string(), Vec::new())))
    }

    /// A type body the snippet declares binds its own `$?CLASS`, and a
    /// role's `$?ROLE` too.
    // Cost: O(1).
    pub(super) fn declare_type_body_vars(&mut self, stmt: &Stmt) {
        self.declare(&wk::class_decl().resolve());
        // A package body whose kind the statement does not spell (an
        // `augment`, a type body's moved run-time part) may be a role's.
        if !matches!(stmt, Stmt::ClassDecl { .. }) {
            self.declare(&wk::role_decl().resolve());
        }
    }

    /// Whether the `EVAL` runs in the body of the class (for `$?CLASS`) or
    /// role (for `$?ROLE`) it is lexically inside. A type body's own
    /// statements run with no method record to ask.
    // Cost: O(1) registry probes.
    fn in_type_body_declaring(&self, sym: Symbol) -> bool {
        let package = self.interp.current_package_sym().resolve();
        let is_role = self.interp.types.is_role(&package);
        if sym == wk::class_decl() {
            is_role || self.interp.types.registry().classes.contains_key(package.as_str())
        } else {
            is_role
        }
    }
}
