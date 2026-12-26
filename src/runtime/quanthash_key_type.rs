//! The element type of a `SetHash[T]`, `BagHash[T]` or `MixHash[T]`: every way
//! to name one of its keys checks or coerces it, as `.new` does.

use crate::runtime::Interpreter;
use crate::value::{RuntimeError, Value, ValueView};

impl Interpreter {
    /// The element type of the quant hash `value`, read through its container.
    /// `None` for one that takes any element, and for any other value.
    // Cost: O(1): a copy of the type's name for a parameterized quant hash.
    pub(crate) fn quanthash_key_type(&self, value: &Value) -> Option<String> {
        let held = value.deref_container();
        let held = held.descalarize();
        if !matches!(
            held.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        ) || !self.types.has_container_type_metadata(held)
        {
            return None;
        }
        let declared = self.types.container_type_metadata(held)?.declared_type?;
        let (_, element) = declared.split_once('[')?;
        let element = element.strip_suffix(']').unwrap_or(element);
        (!matches!(element, "" | "Any" | "Mu")).then(|| element.to_string())
    }

    /// `keys` as elements of the quant hash `container`: checked against its
    /// element type, or coerced to it (`SetHash[Int()]`).
    // Cost: O(1) for an untyped quant hash; else one check or coercion a key.
    pub(crate) fn quanthash_keys(
        &mut self,
        container: &Value,
        keys: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        match self.quanthash_key_type(container) {
            Some(of) => self.apply_quanthash_element_param(&Some(vec![of]), keys),
            None => Ok(keys),
        }
    }

    /// The leading `keys` that are elements of the quant hash `container`, and
    /// the error of the first one that is none: `.set` and `.add` take a list
    /// key by key, so those before it are stored.
    // Cost: as `quanthash_keys`.
    pub(crate) fn quanthash_key_prefix(
        &mut self,
        container: &Value,
        keys: Vec<Value>,
    ) -> (Vec<Value>, Option<RuntimeError>) {
        let Some(of) = self.quanthash_key_type(container) else {
            return (keys, None);
        };
        let of = Some(vec![of]);
        let mut accepted = Vec::with_capacity(keys.len());
        for key in keys {
            match self.apply_quanthash_element_param(&of, vec![key]) {
                Ok(key) => accepted.extend(key),
                Err(error) => return (accepted, Some(error)),
            }
        }
        (accepted, None)
    }

    /// [`Self::quanthash_subscript`] for an element that is about to be stored
    /// or removed. A Set, Bag or Mix refuses that whatever the key is, so its
    /// key is not looked at.
    // Cost: as there.
    pub(crate) fn quanthash_changed_subscript(
        &mut self,
        container: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        let held = container.deref_container();
        if !crate::runtime::quanthash_elem_ref::is_mutable_quanthash(held.descalarize()) {
            return Ok(index);
        }
        self.quanthash_subscript(container, index)
    }

    /// [`Self::quanthash_keys`] for the subscript `index`: one key, or a list
    /// of them for a slice.
    // Cost: as there.
    pub(crate) fn quanthash_subscript(
        &mut self,
        container: &Value,
        index: Value,
    ) -> Result<Value, RuntimeError> {
        if matches!(index.view(), ValueView::Whatever | ValueView::Nil)
            || self.quanthash_key_type(container).is_none()
        {
            return Ok(index);
        }
        let slice = match index.view() {
            ValueView::Array(keys, kind) if !kind.is_itemized() => Some(keys.items().to_vec()),
            _ => None,
        };
        match slice {
            Some(keys) => Ok(Value::array(self.quanthash_keys(container, keys)?)),
            None => {
                let mut keys = self.quanthash_keys(container, vec![index])?;
                Ok(keys.pop().unwrap_or(Value::NIL))
            }
        }
    }
}
