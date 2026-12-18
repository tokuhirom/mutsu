//! A nested compound declaration installed into an outer package (#21572).
//!
//! `class X::Imported::Boom` inside `unit module M` is named
//! `M::X::Imported::Boom`, but rakudo installs it where the first segment of
//! the written name resolves: `X` is CORE's package, so the stub
//! `X::Imported` is created inside it and holds `Boom`. The importer then
//! writes `X::Imported::Boom` and `X::Imported.WHO.keys` is `(Boom)`. mutsu
//! keeps the type under its qualified name and binds the written spelling in
//! the `our` store to it, so both the name and the stash walk find it (the
//! intermediate `X::Imported` is a namespace through that binding).

use super::*;

impl Interpreter {
    /// After registering the type `qualified` written as `written` (a
    /// compound name the enclosing package qualified), install it under
    /// `written` when that name's first segment names a package that exists
    /// outside the declaring package.
    // Cost: O(s * n), s = the written name's segments, n = its length.
    pub(crate) fn install_into_outer_package(&mut self, written: &str, qualified: &str) {
        use crate::qualified::{known_symbol, package_ancestors, package_parent};
        if written == qualified {
            return;
        }
        let Some(parent) = package_parent(known_symbol(written)) else {
            return;
        };
        let ancestors: Vec<Symbol> = package_ancestors(parent).collect();
        let Some(head) = ancestors.last().copied() else {
            return;
        };
        if !self.names_outer_package_head(head.as_str(), qualified, written) {
            return;
        }
        self.set_our_var_exact(
            written.to_string(),
            Value::package(Symbol::intern(qualified)),
        );
    }

    /// Whether `head`, the first segment of `written`, names a package outside
    /// the one that qualified it into `qualified`: one of CORE's exception
    /// namespaces (`X`, `CX`) or a global type, unless the declaring package
    /// has a nested package of that name itself (`M::X`).
    // Cost: O(n), n = length of `qualified`, plus two registry probes.
    fn names_outer_package_head(&self, head: &str, qualified: &str, written: &str) -> bool {
        let Some(outer) = qualified.strip_suffix(written) else {
            return false;
        };
        let own_head = format!("{outer}{head}");
        !self.has_type_direct(&own_head)
            && !self.types.registry().package_kinds.contains_key(&own_head)
            && (matches!(head, "X" | "CX") || self.has_type_direct(head))
    }
}
