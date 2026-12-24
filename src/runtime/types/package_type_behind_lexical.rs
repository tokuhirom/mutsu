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
        if self.types.core_pin_depth > 0 || !crate::qualified::is_qualified_str(name) {
            return None;
        }
        let package = self.current_package_sym();
        let in_global = crate::qualified::is_global_package(package);
        let relative = name
            .strip_prefix("GLOBAL::")
            .map(|rest| (rest, true))
            .or_else(|| name.strip_prefix("OUR::").map(|rest| (rest, in_global)));
        // `head` is the first part of the name after its package.
        let (head, own) = if let Some((rest, of_global)) = relative {
            let rest = Symbol::intern(rest);
            let own = if of_global {
                rest
            } else {
                crate::qualified::qualified(package, rest)
            };
            (crate::qualified::package_ancestors(rest).last()?, own)
        } else if in_global {
            return None;
        } else {
            let own = Symbol::intern(name);
            let top = crate::qualified::package_ancestors(own)
                .find(|part| crate::qualified::package_parent(*part) == Some(package))?;
            (crate::qualified::unqualified_part(top), own)
        };
        let head = head.as_str();
        // A lexical type is bound under its storage name; a constant is a term.
        // A captured binding is held in a cell.
        let hides = |bound: &Value| match bound.deref_container().view() {
            ValueView::Package(ty) => ty.as_str().contains('\u{0}'),
            _ => true,
        };
        let hidden = self.env.get(head).is_some_and(hides)
            || self.term_binding(head).as_ref().is_some_and(hides);
        (hidden && self.has_type_direct(own.as_str())).then_some(own)
    }
}

/// The spelling of the package's type `own` that no scope's lexical type of
/// the same short name can take over. A qualified name is looked up from its
/// package; a type of GLOBAL has no other name than the short one.
// Cost: O(|own|).
pub(crate) fn pinned_type_spelling(own: Symbol, smiley: Option<&str>) -> String {
    let smiley = smiley.unwrap_or("");
    if crate::qualified::is_qualified(own) {
        format!("{own}{smiley}")
    } else {
        format!("CORE::{own}{smiley}")
    }
}
