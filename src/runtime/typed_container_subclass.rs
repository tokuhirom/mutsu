//! The element type an `is Array[T]` / `is Hash[V, K]` subclass inherits: its
//! instances keep their elements in a container of the parent's own type, so
//! the element checks, the gap filler and `.of` are the parent's.

use super::*;

/// Whether the class name `parent` is a parameterized `base` (`Array[Int]` for `Array`).
// Cost: O(1).
fn is_parameterized(parent: &str, base: &str) -> bool {
    parent
        .strip_prefix(base)
        .is_some_and(|rest| rest.starts_with('[') && rest.ends_with(']'))
}

impl Interpreter {
    /// The parameterized `Array[T]` / `Hash[V, K]` the class `class_key`
    /// inherits from, nearest first. `base` is `Array` or `Hash`.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn parameterized_container_parent(
        &mut self,
        class_key: &str,
        base: &str,
    ) -> Option<Symbol> {
        self.types
            .class_mro(class_key)
            .iter()
            .copied()
            .find(|parent| is_parameterized(parent.as_str(), base))
    }

    /// The backing array of a fresh `is Array` / `is List` instance holding
    /// `items`: built by the parameterized parent's own constructor when there
    /// is one, which checks every element.
    // Cost: O(m + e) plus the element checks, m = classes in the MRO, e = items.
    pub(crate) fn positional_subclass_storage(
        &mut self,
        class_key: &str,
        items: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        match self.parameterized_container_parent(class_key, "Array") {
            // One Positional argument spreads into its elements, so none of
            // `items` is taken apart.
            Some(typed) => self.dispatch_new(Value::package(typed), vec![Value::real_array(items)]),
            None => Ok(self.types.positional_base_storage(class_key, items)),
        }
    }

    /// [`Self::positional_subclass_storage`] for an `is Hash` / `is Map`
    /// subclass: an object hash parent keeps its keys' identity (#20753).
    // Cost: O(m + e) plus the element checks, m = classes in the MRO, e = args.
    pub(crate) fn associative_subclass_storage(
        &mut self,
        class_key: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        match self.parameterized_container_parent(class_key, "Hash") {
            Some(typed) => self.dispatch_new(Value::package(typed), args),
            None => Ok(self.associative_base_storage(class_key, args)),
        }
    }

    /// The typed container standing for `value` in a check against
    /// `Array[T]`, `Positional[T]`, `Hash[V]` or `Associative[V]`, when `value`
    /// is an instance or the type object of a class that inherits from a
    /// parameterized `Array` / `Hash`.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn typed_container_behind(&mut self, value: &Value) -> Option<Value> {
        let class = match value.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) if !name.as_str().ends_with(']') => name,
            _ => return None,
        };
        if !self.has_type_direct(class.as_str()) {
            return None;
        }
        let (typed, fresh) = match self.parameterized_container_parent(class.as_str(), "Array") {
            Some(typed) => (typed, Value::real_array(Vec::new())),
            None => (
                self.parameterized_container_parent(class.as_str(), "Hash")?,
                Value::hash(ValueMap::default()),
            ),
        };
        let name = typed.as_str();
        let args = name.split_once('[')?.1.strip_suffix(']')?;
        let args = crate::runtime::types::split_generic_args(args);
        let info = ContainerTypeInfo {
            value_type: args.first()?.trim().to_string(),
            key_type: args.get(1).map(|key| key.trim().to_string()),
            declared_type: Some(name.to_string()),
        };
        Some(self.tag_container_metadata(fresh, info))
    }
}
