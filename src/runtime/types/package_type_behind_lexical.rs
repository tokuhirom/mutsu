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
    ///
    /// An unqualified name is answered when it is a type of the running lexical
    /// package (`Iterable` in `my class Shelf { class Iterable { } }`).
    // Cost: O(n), n = length of `name`, plus hashed probes; O(1) for an
    // unqualified name no lexical package declares a type of.
    pub(crate) fn package_type_behind_lexical(&self, name: &str) -> Option<Symbol> {
        if self.types.core_pin_depth > 0 {
            return None;
        }
        // A lexical type's storage name (`P::Name\0<id>`) is no other type's.
        if name.contains('\u{0}') {
            return None;
        }
        if !crate::qualified::is_qualified_str(name) {
            if self.types.lexical_package_members.is_empty()
                || !self.types.lexical_package_members.contains(&Symbol::intern(name))
            {
                return None;
            }
            return self.type_of_lexical_package(name).as_deref().map(Symbol::intern);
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
        } else if let Some(member) = self.member_of_lexical_type(name) {
            return Some(member);
        } else if in_global {
            return None;
        } else {
            // A name outside the running package, the common case, or the
            // package's own shows in the text.
            let text = package.as_str();
            if !name.starts_with(text) || name.as_bytes().get(text.len()) != Some(&b':') {
                return None;
            }
            let own = Symbol::intern(name);
            let top = crate::qualified::package_ancestors(own)
                .find(|part| crate::qualified::package_parent(*part) == Some(package))?;
            (crate::qualified::unqualified_part(top), own)
        };
        // A lexical type is bound under its storage name; a constant is a term.
        // A captured binding is held in a cell.
        // The types of a lexical package have a storage name too: a binding of
        // the package's own one hides nothing.
        let hides = |bound: &Value| match bound.deref_container().view() {
            ValueView::Package(ty) => {
                ty.as_str().contains('\u{0}') && ty != crate::qualified::qualified(package, head)
            }
            _ => true,
        };
        let hidden = self.env.get_sym(head).is_some_and(hides)
            || self.term_binding(head.as_str()).as_ref().is_some_and(hides);
        (hidden && self.has_type_direct(own.as_str())).then_some(own)
    }

    /// The registered name of `A::B` where `A` is a lexical type (`my class
    /// A { class B { } }`), which has a storage name of its own: the plain
    /// spelling is the member of another `A`.
    // Cost: O(1) while `A` was only ever bound to its own type, else O(n), n =
    // length of `name`, plus hashed probes.
    pub(in crate::runtime) fn member_of_lexical_type(&self, name: &str) -> Option<Symbol> {
        let own = Symbol::intern(name);
        let head = crate::qualified::outermost_package(own).filter(|head| *head != own)?;
        // Nothing ever bound `A` to a type but its own, so to no lexical one.
        if !crate::symbol::may_bind_foreign(head) {
            return None;
        }
        // The env may show the `A` of the scope that called the running code.
        let owner = match self.written_package(head) {
            Some(written) => written,
            None => {
                // A captured binding is held in a cell.
                let ValueView::Package(bound) = self.env.get(head.as_str())?.deref_container().view()
                else {
                    return None;
                };
                bound
            }
        };
        if !owner.as_str().contains('\u{0}') {
            return None;
        }
        let rest = &name[head.as_str().len() + 2..];
        let member = crate::qualified::qualified(owner, Symbol::intern(rest));
        self.has_type_direct(member.as_str()).then_some(member)
    }
}

/// The spelling of the registered type `own` that no scope's lexical type of
/// the same short name can take over. A storage name (`A\0<id>::B`) is one
/// already, and a qualified name is looked up from its package; a type of
/// GLOBAL has no other name than the short one.
// Cost: O(n), n = length of the name.
pub(crate) fn pinned_type_name(own: Symbol, smiley: Option<&str>) -> String {
    let smiley = smiley.unwrap_or("");
    if crate::qualified::is_qualified(own) || own.as_str().contains('\u{0}') {
        format!("{own}{smiley}")
    } else {
        format!("CORE::{own}{smiley}")
    }
}
