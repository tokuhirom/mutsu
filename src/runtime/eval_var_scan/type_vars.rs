//! `$?ROLE` and `$?CLASS` in an `EVAL` snippet (#16099).
//!
//! Both are lexicals of a role or class body. A snippet sees them only where
//! a role or class encloses it lexically: a method, a nested block or sub of
//! one, the type body itself, or a type the snippet declares. A sub that a
//! role's or class's method merely calls does not see its caller's, and
//! rakudo raises `X::Undeclared` at compile time.
use super::*;

impl UndeclaredVars<'_> {
    /// The verdict on `$?ROLE` / `$?CLASS`, or `None` for any other name.
    // Cost: O(d) hash probes, d = scopes and env tiers.
    pub(super) fn undeclared_type_var(&self, name: &str) -> Option<Option<Undeclared>> {
        if !matches!(name, "?ROLE" | "?CLASS") {
            return None;
        }
        let declared = self.is_declared(name)
            || self.caller_scope_declares(name)
            || self.env_declares(name)
            || self.in_type_body_declaring(name);
        Some((!declared).then(|| ("$", name.to_string(), Vec::new())))
    }

    /// A type body the snippet declares binds its own `$?CLASS`, and a
    /// role's `$?ROLE` too.
    // Cost: O(1).
    pub(super) fn declare_type_body_vars(&mut self, stmt: &Stmt) {
        self.declare("?CLASS");
        if matches!(stmt, Stmt::RoleDecl { .. }) {
            self.declare("?ROLE");
        }
    }

    /// Whether the `EVAL` runs in the body of the class (for `$?CLASS`) or
    /// role (for `$?ROLE`) it is lexically inside: a type body's own
    /// statements bind no `?CLASS`/`?ROLE` entry, a method's do.
    // Cost: O(1) registry probes.
    fn in_type_body_declaring(&self, name: &str) -> bool {
        let package = self.interp.current_package_sym().resolve();
        let is_role = self.interp.is_role(&package);
        match name {
            "?CLASS" => is_role || self.interp.registry().classes.contains_key(package.as_str()),
            _ => is_role,
        }
    }
}
