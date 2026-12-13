//! A nested compound declaration installed into an outer package (#21572).
//!
//! `class X::Imported::Boom` inside `unit module M` is named
//! `M::X::Imported::Boom`, but rakudo installs it where the first segment of
//! the written name resolves: `X` is CORE's package, so the stub
//! `X::Imported` is created inside it and holds `Boom`. The importer then
//! writes `X::Imported::Boom` and `X::Imported.WHO.keys` is `(Boom)`. mutsu
//! keeps the type under its qualified name and binds the written spelling in
//! the `our` store to it, declaring the intermediate packages, so both the
//! name and the stash walk find it.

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
        self.declare_intermediate_packages(parent);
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
            && !self.registry().package_kinds.contains_key(&own_head)
            && (matches!(head, "X" | "CX") || self.has_type_direct(head))
    }

    /// Declare the packages between a type and the outermost package of its
    /// name, `parent` being the type's own package (`Foo::Mine` and `Foo` for
    /// `class Foo::Mine::Boom`), as rakudo creates their stubs. CORE's `X`/`CX`
    /// and a built-in type at the head stay what they are.
    // Cost: O(s * n), s = segments of `parent`, n = its length.
    pub(crate) fn declare_intermediate_packages(&mut self, parent: Symbol) {
        let ancestors: Vec<Symbol> = crate::qualified::package_ancestors(parent).collect();
        let Some(head) = ancestors.last().copied() else {
            return;
        };
        let head_is_core =
            matches!(head.as_str(), "X" | "CX") || Self::is_builtin_type(head.as_str());
        let stop = if head_is_core {
            ancestors.len() - 1
        } else {
            ancestors.len()
        };
        // Outermost first, so each package's parent exists when it is declared.
        for package in ancestors[..stop].iter().rev() {
            let name = package.as_str();
            if !self.has_type_direct(name) && !self.is_known_package(name) {
                self.declare_package_namespace(*package);
            }
        }
    }
}
