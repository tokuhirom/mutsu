//! The owners a late-row walk reads (ADR-11276 §9.143): the receiver's MRO with
//! the built-in roles each class composes, as `.^can` sees them.
//!
//! mutsu's MRO for a built-in type is its class chain only (`Buf[uint8]`,
//! `Any`, `Mu`), while Rakudo answers a method from a role the class composes
//! too (`Blob[uint8]`'s `unpack`, `Setty`'s `default`). The catalog records
//! those roles, so this list puts each one right after the class that composes
//! it, ahead of that class's parent, where Rakudo's method resolution flattens
//! a role's methods. An enum (its type object or a value) has `Enumeration`
//! after its own type.

use super::*;
use std::rc::Rc;

thread_local! {
    /// [`Interpreter::late_walk_owner_syms`] of a plain built-in value, by
    /// its catalog type: the list only depends on the catalog then.
    static BUILTIN_OWNERS: std::cell::RefCell<HashMap<&'static str, Rc<[Symbol]>>> =
        std::cell::RefCell::new(HashMap::new());
}

impl Interpreter {
    /// [`Self::late_walk_owners`] as symbols. A plain built-in value (an
    /// `Array`, a `Str`, ...) whose type no user declaration touches has the
    /// catalog's list, computed once per type: an `MRO_EARLY` call such as
    /// `@x.tail(*-1)` walked the MRO and its roles afresh on every call.
    // Cost: O(1) amortized for a plain built-in value; otherwise as
    // `late_walk_owners` plus one intern per owner.
    pub(crate) fn late_walk_owner_syms(&mut self, target: &Value) -> Rc<[Symbol]> {
        let plain = !matches!(
            target.view(),
            ValueView::Package(_)
                | ValueView::Instance { .. }
                | ValueView::Mixin(..)
                | ValueView::Enum { .. }
                | ValueView::Bool(_)
                | ValueView::RakuAst(_)
                | ValueView::CustomType(_)
                | ValueView::CustomTypeInstance(_)
        );
        let key = plain
            .then(|| self.dispatch_owner_name(target))
            .filter(|owner| {
                !self.types.registry().classes.contains_key(owner)
                    && self.types.registry().hidden_classes.is_empty()
            });
        if let Some(owner) = key
            && let Some(hit) = BUILTIN_OWNERS.with(|m| m.borrow().get(owner).cloned())
        {
            return hit;
        }
        let owners: Rc<[Symbol]> = self
            .late_walk_owners(target)
            .iter()
            .map(|name| Symbol::intern(name))
            .collect();
        if let Some(owner) = key {
            BUILTIN_OWNERS.with(|m| m.borrow_mut().insert(owner, owners.clone()));
        }
        owners
    }

    /// The owners of a late-row walk for `target`, most specific first.
    // Cost: O(m * r), m = MRO length, r = roles a catalog class composes (one
    // catalog hash probe per class).
    pub(crate) fn late_walk_owners(&mut self, target: &Value) -> Vec<String> {
        let mro = self.classhow_mro_unhidden_names(target);
        let strs: Vec<&str> = mro.iter().map(String::as_str).collect();
        let mut owners = Vec::with_capacity(mro.len() + 4);
        for (m, class) in mro.iter().enumerate() {
            owners.push(class.clone());
            if m == 0 && self.types.is_enum_receiver(target) {
                owners.push("Enumeration".to_string());
            }
            let Some(info) = crate::builtin_types::catalog::builtin_type_info(class) else {
                continue;
            };
            for role in info.roles {
                if crate::builtin_types::catalog::composes_role_at(&strs, m, role) {
                    let bare = role.split('[').next().unwrap_or(role);
                    if !owners.iter().any(|owner| owner == bare) {
                        owners.push(bare.to_string());
                    }
                }
            }
        }
        owners
    }

}

impl crate::runtime::type_state::TypeState {
    /// Whether `target` is an enum's type object or one of its values.
    // Cost: O(1) (one registry probe).
    fn is_enum_receiver(&self, target: &Value) -> bool {
        match target.view() {
            // `Bool` is the core's own enum.
            ValueView::Enum { .. } | ValueView::Bool(_) => true,
            ValueView::Package(name) => {
                name == crate::sym!("Bool") || self.registry().enum_types.contains_key(&*name.resolve())
            }
            _ => false,
        }
    }
}
