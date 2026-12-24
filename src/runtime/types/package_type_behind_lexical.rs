//! A package's own type while a lexical declaration hides its short name
//! (#23445): `GLOBAL::Name`, `OUR::Name` and, inside `package P`, `P::Name`
//! name the package's type in a block that declares `my class Name`.

use super::*;

impl Interpreter {
    /// The registered name of the type `name` spells through its package
    /// (`GLOBAL::Name`, `OUR::Name`, `P::Name` inside `P`) while a lexical
    /// declaration of the same short name hides it, which every other lookup
    /// of these spellings answers. `None` when nothing hides it, or the
    /// package declares no such type.
    // Cost: O(n), n = length of `name`, plus hashed probes; O(1) for an
    // unqualified name.
    pub(crate) fn package_type_behind_lexical(&self, name: &str) -> Option<Symbol> {
        if self.types.core_pin_depth > 0 || !name.contains("::") {
            return None;
        }
        let package = self.current_package_sym();
        let in_global = crate::qualified::is_global_package(package);
        let (rest, own) = if let Some(rest) = name.strip_prefix("GLOBAL::") {
            (rest, Symbol::intern(rest))
        } else if let Some(rest) = name.strip_prefix("OUR::") {
            let rest_sym = Symbol::intern(rest);
            let own = if in_global {
                rest_sym
            } else {
                crate::qualified::qualified(package, rest_sym)
            };
            (rest, own)
        } else if in_global {
            return None;
        } else {
            let rest = name.strip_prefix(package.as_str())?.strip_prefix("::")?;
            (rest, Symbol::intern(name))
        };
        let head = rest.split("::").next()?;
        // A lexical type is bound under its storage name; a constant is a term.
        let hides = |bound: &Value| match bound.view() {
            ValueView::Package(ty) => ty.as_str().contains('\u{0}'),
            _ => true,
        };
        let hidden = self.env.get(head).is_some_and(hides)
            || self.term_binding(head).as_ref().is_some_and(hides);
        (hidden && self.has_type_direct(own.as_str())).then_some(own)
    }
}
