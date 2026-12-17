//! A stub of a nested compound type name that forward-declares an existing
//! type (#20524).
//!
//! `class Gen { method m { class Gen::Table { ... }; Gen::Table.new(...) } }`
//! followed by `class Gen::Table { method new(@a, @b) { ... } }` (Terminal::
//! Table's `Generator.rakumod`): rakudo installs the stub at `Gen::Table` --
//! the package the written name's head resolves to -- so the top-level
//! `class Gen::Table` is that stub's definition, and the method's
//! `Gen::Table.new` calls the custom `new` (probed on 2026.11). In mutsu the
//! top-level declaration is registered first, so when the stub runs, its
//! written name already denotes the defined type. Registering the stub under
//! its nested name `Gen::Gen::Table` then made that empty class take the
//! written name over (the `unit class Foo::Bar; class Foo::Bar { }` rule).
//!
//! What stays different: rakudo reports the type's `.^name` as the stub's
//! nested `Gen::Gen::Table`; mutsu keeps the definition's `Gen::Table`.

use super::*;

impl Interpreter {
    /// Whether a nested compound stub (`class A::B { ... }` declared in
    /// package `A`, written as `written` = `A::B`) only forward-declares the
    /// type its written name already denotes, and so declares nothing.
    // Cost: O(n), n = length of `written` (hash lookups).
    pub(super) fn nested_compound_stub_is_forward_decl(&self, written: &str) -> bool {
        self.has_type_direct(written) && !self.types.registry().class_stubs.contains(written)
    }
}
