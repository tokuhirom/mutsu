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

use super::{ArrayData, ArrayKind, RuntimeError, Value};

/// A `Nil` stored into an element of a native array (`my int @a`): a native
/// element is not a `Scalar`, so it has no default to restore and the store is
/// refused (#21189). `native_type` is the element type (`int`, `uint8`,
/// `num32`, `str`, ...). The read-side default of the same element (`my int @a;
/// @a[5]` is `0`) is [`Self::zero`].
#[derive(Debug, Clone, PartialEq)]
pub struct NativeNilStore {
    pub native_type: String,
    /// The refused value: `Nil`, or a type object (`@a.push(Int)`, `@a = 1,
    /// Any`), which a native element cannot hold either (#21395).
    pub got: Value,
}

/// Whether a native element (`my int @a`) refuses `v` outright: `Nil` and a
/// type object box no native value (#21189, #21395). Any other value goes on
/// to the element's ordinary type check or coercion.
// Cost: O(1).
pub fn native_store_refuses(v: &Value) -> bool {
    match v.view() {
        super::ValueView::Nil => true,
        // The null string of `nqp::null_s` is a native string.
        super::ValueView::Package(name) => name != crate::sym!("VMNullStr"),
        _ => false,
    }
}

/// Which store a [`NativeNilStore`] refusal came from: rakudo words each one
/// differently.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum NativeNilStoreOp {
    /// `@a[$i] = Nil`, `@a.ASSIGN-POS($i, Nil)`.
    Element(i64),
    /// `@a.push(Nil)`.
    Push,
    /// `@a.unshift(Nil)`.
    Unshift,
    /// `@a.append(Nil)`, `@a.prepend(Nil)`, `@a.splice(..., Nil)`.
    Grow,
    /// A whole-array list assignment: `@a = 1, Nil`, `my int @a = 1, Nil`,
    /// `@a.STORE((1, Nil))`.
    List,
}

impl NativeNilStore {
    /// The refusal for a node whose element type is `value_type`, when that
    /// type is native.
    // Cost: O(1).
    pub fn for_type(value_type: &str) -> Option<Self> {
        crate::native_values::native_element_default(value_type).map(|_| Self {
            native_type: value_type.to_string(),
            got: Value::NIL,
        })
    }

    /// This refusal, naming `got` as the refused value.
    // Cost: O(1).
    pub fn with_got(self, got: Value) -> Self {
        Self { got, ..self }
    }

    /// This refusal, naming the first value of `values` a native element
    /// refuses (see [`native_store_refuses`]).
    // Cost: O(k), k = values before the first refused one.
    pub fn with_first_refused<'a>(self, values: impl IntoIterator<Item = &'a Value>) -> Self {
        match values.into_iter().find(|v| native_store_refuses(v)) {
            Some(v) => self.with_got(v.clone()),
            None => self,
        }
    }

    /// The refused value's type name as rakudo shows it.
    // Cost: O(1).
    fn got_name(&self) -> String {
        match self.got.view() {
            super::ValueView::Package(name) => {
                crate::value::user_facing_type_name(name.as_str()).into_owned()
            }
            _ => "Nil".to_string(),
        }
    }

    /// The native element's zero: what a *read* of a missing element answers,
    /// and what a slice store (`@a[0, 1] = Nil, Nil`) leaves, as rakudo's does.
    // Cost: O(1).
    pub fn zero(&self) -> Value {
        crate::native_values::native_element_default(&self.native_type).unwrap_or(Value::NIL)
    }

    /// The array class family rakudo names in its message: `int` for every
    /// signed width, `uint` for the unsigned ones, `num` for every float.
    // Cost: O(1).
    fn family(&self) -> &'static str {
        let t = self.native_type.as_str();
        if t == "str" {
            "str"
        } else if t.starts_with("num") {
            "num"
        } else if t.starts_with('u') || t == "size_t" {
            "uint"
        } else {
            "int"
        }
    }

    /// The exception rakudo raises for this store.
    // Cost: O(1).
    pub fn into_error(self, op: NativeNilStoreOp) -> RuntimeError {
        let family = self.family();
        match op {
            NativeNilStoreOp::Grow | NativeNilStoreOp::List => {
                // An unbox of the type object: `append` says "to int." where a
                // list assignment says "to an int."; a num/str says "a" in both.
                let target = match (family, op) {
                    ("int" | "uint", NativeNilStoreOp::Grow) => "int".to_string(),
                    ("int" | "uint", _) => "an int".to_string(),
                    (other, _) => format!("a {other}"),
                };
                let got = self.got_name();
                RuntimeError::new(format!("Cannot unbox a type object ({got}) to {target}."))
            }
            _ => {
                let got = self.got_name();
                self.into_type_check(op, &format!("{got} ({got})"))
            }
        }
    }

    /// The `X::TypeCheck` rakudo raises for a store of one element whose type
    /// is wrong, its message showing the refused value as `shown`.
    // Cost: O(1).
    pub fn into_type_check(self, op: NativeNilStoreOp, shown: &str) -> RuntimeError {
        let family = self.family();
        let operation = match op {
            NativeNilStoreOp::Element(i) => {
                format!("assignment to {family} array element #{i}")
            }
            NativeNilStoreOp::Push => format!("push to {family} array"),
            NativeNilStoreOp::Unshift => format!("unshift to {family} array"),
            NativeNilStoreOp::Grow | NativeNilStoreOp::List => {
                format!("assignment to {family} array")
            }
        };
        let message = format!(
            "Type check failed in {operation}; expected {} but got {shown}",
            self.native_type
        );
        let mut attrs = crate::value::ValueMap::default();
        attrs.insert("operation".to_string(), Value::str(operation));
        attrs.insert(
            "expected".to_string(),
            Value::package(crate::symbol::Symbol::intern(&self.native_type)),
        );
        attrs.insert("got".to_string(), self.got.clone());
        attrs.insert("message".to_string(), Value::str(message));
        RuntimeError::typed("X::TypeCheck", attrs)
    }
}

impl ArrayData {
    /// What a `Nil` stored into an element of this node, seen through a handle
    /// of `kind`, becomes: the explicit `is default(...)`, else a native
    /// element type's zero, else `nominal(value_type)` for a typed node, else
    /// `Any` for a real Array. `Value::NIL` means the `Nil` stays (a `List`).
    // Cost: O(1) plus one `nominal` call for a node with a non-native element
    // type.
    pub fn nil_store_default(&self, kind: ArrayKind, nominal: impl FnOnce(&str) -> Value) -> Value {
        self.checked_nil_store(kind, nominal)
            .unwrap_or_else(|native| native.zero())
    }

    /// [`Self::nil_store_default`] for an actual store: a native element
    /// refuses the `Nil` instead of taking its zero (#21189).
    // Cost: O(1) plus one `nominal` call for a node with a non-native element
    // type.
    pub fn checked_nil_store(
        &self,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) -> Result<Value, NativeNilStore> {
        if let Some(default) = &self.default {
            return Ok((**default).clone());
        }
        if self.has_type_meta() {
            let value_type = self.value_type.as_deref().unwrap_or("");
            if let Some(native) = NativeNilStore::for_type(value_type) {
                return Err(native);
            }
            // Metadata with no element-type constraint defaults like an
            // untyped container.
            if value_type.is_empty() {
                return Ok(Value::package(crate::symbol::wk::any()));
            }
            return Ok(nominal(value_type));
        }
        Ok(if kind.is_real_array() {
            Value::package(crate::symbol::wk::any())
        } else {
            Value::NIL
        })
    }

    /// Store `value` at index `i` (growing with hole markers past the end, as
    /// [`ArrayData::store_element`] does), decaying a `Nil` to
    /// [`Self::checked_nil_store`]. A `Nil` into a native element is refused
    /// and leaves the node unchanged.
    // Cost: O(1) amortized, plus the growth of `store_element` and one
    // `nominal` call when `value` is `Nil`.
    pub fn store_elem(
        &mut self,
        i: usize,
        value: Value,
        kind: ArrayKind,
        nominal: impl FnOnce(&str) -> Value,
    ) -> Result<(), NativeNilStore> {
        let value = if value.is_nil() {
            self.checked_nil_store(kind, nominal)?
        } else {
            value
        };
        if native_store_refuses(&value)
            && let Some(native) = self.native_element_refusal()
        {
            return Err(native.with_got(value));
        }
        self.store_element(i, value);
        Ok(())
    }

    /// The refusal a native element type makes, `None` for any other node.
    // Cost: O(1).
    pub fn native_element_refusal(&self) -> Option<NativeNilStore> {
        if !self.has_type_meta() {
            return None;
        }
        NativeNilStore::for_type(self.value_type.as_deref().unwrap_or(""))
    }

    /// Decay every live `Nil` element in place, after a bulk build put the
    /// elements in without going through a store. Answers whether anything
    /// changed. The default is computed once, and only when a `Nil` is there.
    // Cost: O(e), e = elements, plus one `nominal` call when a `Nil` is found.
    pub fn decay_nil_elems(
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
    pub fn decay_nil_elems_to(&mut self, default: &Value) -> bool {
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
        node.store_elem(1, Value::NIL, ArrayKind::List, no_nominal)
            .unwrap();
        assert!(node[1].is_nil());
    }

    #[test]
    fn is_default_wins() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.default = Some(Box::new(Value::int(7)));
        node.value_type = Some("Int".to_string());
        node.store_elem(0, Value::NIL, ArrayKind::Array, no_nominal)
            .unwrap();
        assert_eq!(node[0], Value::int(7));
    }

    #[test]
    fn typed_node_asks_for_the_nominal_type() {
        let mut node = ArrayData::new(vec![Value::int(1)]);
        node.value_type = Some("Int".to_string());
        node.store_elem(0, Value::NIL, ArrayKind::Array, |t| {
            Value::package(crate::symbol::Symbol::intern(t))
        })
        .unwrap();
        assert_eq!(node[0], Value::package(crate::sym!("Int")));
    }

    #[test]
    fn native_node_refuses_nil_store_and_reads_zero() {
        let mut node = ArrayData::new(vec![Value::int(3)]);
        node.value_type = Some("int".to_string());
        let refused = node
            .store_elem(0, Value::NIL, ArrayKind::Array, no_nominal)
            .unwrap_err();
        assert_eq!(refused.native_type, "int");
        assert_eq!(node[0], Value::int(3));
        assert_eq!(
            node.nil_store_default(ArrayKind::Array, no_nominal),
            Value::int(0)
        );
    }

    #[test]
    fn native_node_refuses_type_object_store() {
        let mut node = ArrayData::new(vec![Value::int(3)]);
        node.value_type = Some("int".to_string());
        let int_type = Value::package(crate::sym!("Int"));
        let refused = node
            .store_elem(0, int_type.clone(), ArrayKind::Array, no_nominal)
            .unwrap_err();
        assert_eq!(refused.got, int_type);
        assert_eq!(node[0], Value::int(3));
    }

    #[test]
    fn store_past_end_leaves_holes_and_decays() {
        let mut node = ArrayData::new(vec![]);
        node.store_elem(2, Value::NIL, ArrayKind::Array, no_nominal)
            .unwrap();
        assert_eq!(node.len(), 3);
        assert_eq!(node[2], any());
        assert!(node.hole_at(0));
        assert!(!node.hole_at(2));
    }

    #[test]
    fn non_nil_store_is_unchanged() {
        let mut node = ArrayData::new(vec![]);
        node.store_elem(0, Value::int(5), ArrayKind::Array, no_nominal)
            .unwrap();
        assert_eq!(node[0], Value::int(5));
    }
}
