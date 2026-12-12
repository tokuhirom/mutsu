//! The one home of ADR-0049's store-time `Nil` decay for `Array` elements
//! (ADR-19506 option A).
//!
//! An element of a real `Array` is a `Scalar`, and a `Scalar` cannot hold
//! `Nil`: storing one restores the array's own default (`is default(...)`,
//! then a native element type's zero, then the element type object, then
//! `Any`). A `List` element is not a container, so a `Nil` stored there stays.
//! List vs Array is a property of the *handle* (`ArrayKind`), not of the node,
//! which is why every entry takes the `kind` it is written through.
//!
//! The only part of the default this layer cannot compute is the nominal type
//! object of a non-native element type (`my P() @a` defaults to `P`, a type
//! capture or a `constant` alias resolves through the env), so each entry takes
//! a `nominal` callback the runtime supplies. It is called at most once, and
//! only when a `Nil` is actually stored.
//!
//! Binding (`@a[0] := Nil`) is not a store and keeps its `Nil`; it does not go
//! through here.

use super::{ArrayData, ArrayKind, Value};

impl ArrayData {
    /// What a `Nil` stored into an element of this node, seen through a handle
    /// of `kind`, becomes: the explicit `is default(...)`, else a native
    /// element type's zero, else `nominal(value_type)` for a typed node, else
    /// `Any` for a real Array. `Value::NIL` means the `Nil` stays (a `List`).
    // Cost: O(1) plus one `nominal` call for a node with a non-native element
    // type.
    pub(crate) fn nil_store_default(
        &self,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) -> Value {
        if let Some(default) = &self.default {
            return (**default).clone();
        }
        if self.has_type_meta() {
            let value_type = self.value_type.as_deref().unwrap_or("");
            if let Some(zero) = crate::native_types::native_element_default(value_type) {
                return zero;
            }
            // Metadata with no element-type constraint defaults like an
            // untyped container.
            if value_type.is_empty() {
                return Value::package(crate::symbol::wk::any());
            }
            return nominal(value_type);
        }
        if kind.is_real_array() {
            Value::package(crate::symbol::wk::any())
        } else {
            Value::NIL
        }
    }

    /// Store `value` at index `i` (growing with hole markers past the end, as
    /// [`ArrayData::store_element`] does), decaying a `Nil` to
    /// [`Self::nil_store_default`].
    // Cost: O(1) amortized, plus the growth of `store_element` and one
    // `nominal` call when `value` is `Nil`.
    pub(crate) fn store_elem(
        &mut self,
        i: usize,
        value: Value,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) {
        let value = if value.is_nil() {
            self.nil_store_default(kind, nominal)
        } else {
            value
        };
        self.store_element(i, value);
    }

    /// Decay every live `Nil` element in place, after a bulk build put the
    /// elements in without going through a store. Answers whether anything
    /// changed. The default is computed once, and only when a `Nil` is there.
    // Cost: O(e), e = elements, plus one `nominal` call when a `Nil` is found.
    pub(crate) fn decay_nil_elems(
        &mut self,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) -> bool {
        if !self.iter().any(Value::is_nil) {
            return false;
        }
        let default = self.nil_store_default(kind, nominal);
        self.decay_nil_elems_to(&default)
    }

    /// [`Self::decay_nil_elems`] for a caller that resolved the default
    /// itself, because the target's declaration knows more than the node does
    /// yet: a whole-variable assignment runs before the variable's `is
    /// default(...)` / element type is tagged onto the new node
    /// (`Interpreter::assign_store_nil_default`). A `Nil` default keeps the
    /// elements.
    // Cost: O(e), e = elements.
    pub(crate) fn decay_nil_elems_to(&mut self, default: &Value) -> bool {
        if default.is_nil() || !self.iter().any(Value::is_nil) {
            return false;
        }
        for item in self.live_mut() {
            if item.is_nil() {
                *item = default.clone();
            }
        }
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn no_nominal(t: &str) -> Value {
        panic!("unexpected nominal lookup for {t}")
    }

    fn any() -> Value {
        Value::package(crate::symbol::wk::any())
    }

    #[test]
    fn untyped_array_decays_nil_to_any() {
        let mut node = ArrayData::new(vec![Value::int(1), Value::NIL]);
        assert!(node.decay_nil_elems(ArrayKind::Array, no_nominal));
        assert_eq!(node[1], any());
    }

    #[test]
    fn list_handle_keeps_nil() {
        let mut node = ArrayData::new(vec![Value::NIL]);
        assert!(!node.decay_nil_elems(ArrayKind::List, no_nominal));
        assert!(node[0].is_nil());
        node.store_elem(1, Value::NIL, ArrayKind::List, no_nominal);
        assert!(node[1].is_nil());
    }

    #[test]
    fn is_default_wins() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.default = Some(Box::new(Value::int(7)));
        node.value_type = Some("Int".to_string());
        node.store_elem(0, Value::NIL, ArrayKind::Array, no_nominal);
        assert_eq!(node[0], Value::int(7));
    }

    #[test]
    fn typed_node_asks_for_the_nominal_type() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.value_type = Some("Int".to_string());
        node.store_elem(0, Value::NIL, ArrayKind::Array, |t| {
            Value::package(crate::symbol::Symbol::intern(t))
        });
        assert_eq!(
            node[0],
            Value::package(crate::symbol::Symbol::intern("Int"))
        );
    }

    #[test]
    fn native_node_stores_zero() {
        let mut node = ArrayData::new(vec![Value::int(3)]);
        node.value_type = Some("int".to_string());
        node.store_elem(0, Value::NIL, ArrayKind::Array, no_nominal);
        assert_eq!(node[0], Value::int(0));
    }

    #[test]
    fn store_past_end_leaves_holes_and_decays() {
        let mut node = ArrayData::new(vec![]);
        node.store_elem(2, Value::NIL, ArrayKind::Array, no_nominal);
        assert_eq!(node.len(), 3);
        assert_eq!(node[2], any());
        assert!(node.hole_at(0));
        assert!(!node.hole_at(2));
    }

    #[test]
    fn non_nil_store_is_unchanged() {
        let mut node = ArrayData::new(vec![]);
        node.store_elem(0, Value::int(5), ArrayKind::Array, no_nominal);
        assert_eq!(node[0], Value::int(5));
    }
}
