//! The registry key of a role attribute's live cell in a mixin composition,
//! built once per (role identity, attribute name) instead of per access.
//!
//! [`MixinOverrides::role_attribute_key`] names the cell of attribute `name`
//! of role `owner` as `__mutsu_role_attr__\0<identity>\0<name>`, where the
//! identity is the role's composition id when it has one, else its name.
//! Every `$!attr` read in a role method of a mixed-in object (upstream
//! NativeCall's routine wrapper reads several per native call) built that
//! string with `format!` and interned it, ~2k instructions per read. The key
//! is a pure function of the identity and the name, so it is remembered.

use super::MixinOverrides;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueView;
use std::cell::RefCell;

/// Which role a role attribute key belongs to: its composition id, or (for a
/// role without one) its name.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum RoleIdentity {
    Id(u64),
    Name(Symbol),
}

/// Bound on remembered keys. A program composing roles at run time
/// (`$obj but R` in a loop) mints a new composition id each time, so the
/// table is cleared rather than left to grow without limit.
const MAX_KEYS: usize = 4096;

thread_local! {
    static ROLE_ATTR_KEYS: RefCell<rustc_hash::FxHashMap<(RoleIdentity, Symbol), Symbol>> =
        RefCell::new(rustc_hash::FxHashMap::default());
}

impl MixinOverrides {
    /// The identity `owner`'s attribute keys are built from.
    // Cost: O(1) expected: one marker probe.
    fn role_identity(&self, owner: &str) -> RoleIdentity {
        self.get(MetaNs::RoleId.str_key_for_str(owner))
            .and_then(|value| match value.view() {
                ValueView::Int(id) if id != 0 => Some(RoleIdentity::Id(id as u64)),
                _ => None,
            })
            .unwrap_or_else(|| RoleIdentity::Name(Symbol::intern(owner)))
    }

    /// The key of role `owner`'s attribute `name` in this composition's
    /// attribute cell (see the module docs).
    // Cost: O(1) expected after the first build of a (role, attribute) pair;
    // O(|owner| + |name|) for that build.
    pub fn role_attribute_key(&self, owner: &str, name: &str) -> Symbol {
        let [key] = self.role_attribute_keys(owner, [Symbol::intern(name)]);
        key
    }

    /// [`Self::role_attribute_key`] of several attributes of one role: the
    /// role's identity is read once.
    // Cost: O(N) expected after the first build of each pair, as above.
    pub fn role_attribute_keys<const N: usize>(
        &self,
        owner: &str,
        names: [Symbol; N],
    ) -> [Symbol; N] {
        let identity = self.role_identity(owner);
        ROLE_ATTR_KEYS.with(|keys| {
            let mut keys = keys.borrow_mut();
            names.map(|name| {
                if let Some(&key) = keys.get(&(identity, name)) {
                    return key;
                }
                let key = Symbol::intern(&match identity {
                    RoleIdentity::Id(id) => format!("__mutsu_role_attr__\0{id}\0{name}"),
                    RoleIdentity::Name(owner) => {
                        format!("__mutsu_role_attr__\0{}\0{name}", owner.as_str())
                    }
                });
                if keys.len() >= MAX_KEYS {
                    keys.clear();
                }
                keys.insert((identity, name), key);
                key
            })
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn role_attribute_key_is_stable_and_spelled_as_before() {
        let mut overrides = crate::value::ValueMap::default();
        overrides.insert("__mutsu_role__R".to_string(), crate::value::Value::TRUE);
        let value = crate::value::Value::mixin(crate::value::Value::int(0), overrides);
        let ValueView::Mixin(_, state) = value.view() else {
            panic!("expected a mixin");
        };
        let first = state.role_attribute_key("R", "n");
        assert_eq!(first, state.role_attribute_key("R", "n"));
        assert_eq!(first.as_str(), "__mutsu_role_attr__\0R\0n");
        assert_ne!(first, state.role_attribute_key("R", "m"));
        assert_ne!(first, state.role_attribute_key("S", "n"));
        let both = state.role_attribute_keys("R", ["m", "n"].map(Symbol::intern));
        assert_eq!(both, [state.role_attribute_key("R", "m"), first]);
    }
}
