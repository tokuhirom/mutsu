//! The shape of a composition that is one plain role: what a method call site
//! may remember an answer under.
//!
//! `5 but R` makes a new composition node, with a role attribute cell of its
//! own, for every value. What a call of a method answers on it is a function
//! of the role, though, as long as the composition holds nothing else: no
//! second role, no role arguments, no value marker (`5 but "x"`) and no other
//! special marker. Such a composition has a shape, the symbol of the role's
//! name and identity; any other has none.

use super::MixinOverrides;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueView;
use std::sync::atomic::Ordering;

/// Set in a memoized word, so that it is never the zero of "not computed".
const KNOWN: u64 = 1 << 32;

/// The low half of a memoized word that says "no shape".
const NO_SHAPE: u32 = u32::MAX;

impl MixinOverrides {
    /// The shape of this composition when it is one plain role (see the
    /// module docs): the same symbol for every value the role was mixed into.
    // Cost: O(1) once per node; O(m) the first time, m = marker entries.
    pub fn sole_role_shape(&self) -> Option<Symbol> {
        let memo = self.name_suffix.sole_role();
        let word = memo.load(Ordering::Acquire);
        if word != 0 {
            let shape = word as u32;
            return (shape != NO_SHAPE).then(|| Symbol::from_raw(shape));
        }
        let shape = self
            .sole_plain_role()
            .map(|(role, id)| Symbol::intern(&format!("{role}\0{id}")));
        memo.store(
            KNOWN | u64::from(shape.map_or(NO_SHAPE, Symbol::raw)),
            Ordering::Release,
        );
        shape
    }

    /// The one role of this composition and its identity (0 when it has
    /// none), when the markers hold nothing but it and its attributes.
    // Cost: O(m), m = marker entries.
    pub fn sole_plain_role(&self) -> Option<(&str, i64)> {
        let mut sole = None;
        for (key, value) in self.overrides() {
            if let Some(role) = key.strip_prefix(MetaNs::Role.prefix()) {
                if sole.is_some() || !value.truthy() {
                    return None;
                }
                sole = Some(role);
            } else if ![
                MetaNs::RoleSeq,
                // Which `but` or `does` applied the role: it orders roles.
                MetaNs::RoleGroup,
                MetaNs::RoleId,
                MetaNs::Attr,
            ]
            .iter()
            .any(|ns| key.starts_with(ns.prefix()))
            {
                return None;
            }
        }
        let role = sole?;
        let id = match self
            .get(MetaNs::RoleId.str_key_for_str(role))
            .map(crate::value::Value::view)
        {
            Some(ValueView::Int(id)) => id,
            _ => 0,
        };
        Some((role, id))
    }
}

#[cfg(test)]
mod tests {
    use crate::value::{MixinOverrides, Value, ValueMap};

    fn composition(keys: &[&str]) -> MixinOverrides {
        let mut map = ValueMap::default();
        for key in keys {
            map.insert(key.to_string(), Value::TRUE);
        }
        MixinOverrides::new(map)
    }

    #[test]
    fn one_role_has_one_shape() {
        let one = composition(&["__mutsu_role__R", "__mutsu_attr__a"]);
        let other = composition(&[
            "__mutsu_role__R",
            "__mutsu_role_seq__R",
            "__mutsu_role_group__R",
        ]);
        assert!(one.sole_role_shape().is_some());
        assert_eq!(one.sole_role_shape(), other.sole_role_shape());
        let second = composition(&["__mutsu_role__S"]);
        assert_ne!(one.sole_role_shape(), second.sole_role_shape());
    }

    #[test]
    fn anything_else_has_none() {
        for keys in [
            &["__mutsu_role__R", "__mutsu_role__S"][..],
            &["__mutsu_role__R", "__mutsu_role_param__T"],
            &["__mutsu_role__R", "Str"],
            &["Str"],
        ] {
            let node = composition(keys);
            assert_eq!(node.sole_role_shape(), None);
            assert_eq!(node.sole_role_shape(), None);
        }
    }

    #[test]
    fn a_new_marker_drops_the_shape() {
        let mut node = composition(&["__mutsu_role__R"]);
        assert!(node.sole_role_shape().is_some());
        node.overrides_mut()
            .insert("__mutsu_role__S".to_string(), Value::TRUE);
        assert_eq!(node.sole_role_shape(), None);
    }
}
