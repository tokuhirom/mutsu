//! The element type an `is Array[T]` / `is Hash[V, K]` subclass inherits: its
//! instances keep their elements in a container of the parent's own type, so
//! the element checks, the gap filler and `.of` are the parent's.

use super::*;

/// What parameterizes the `Array` or `Hash` a class inherits from.
pub(crate) struct TypedContainerParent {
    /// The arguments as written: `Int` for `is Array[Int]`.
    pub(crate) arguments: String,
    /// Whether `Array[Int]` itself is a parent. The arguments of `L[Int]`
    /// (`class L is Array`) type its elements, but it is no `Array[Int]`.
    pub(crate) inherited: bool,
}

impl crate::runtime::type_state::TypeState {
    /// The nearest class in the MRO of `class_name` that gives `base` (`Array`
    /// or `Hash`) its type arguments: `Array[T]`, or `L[T]` for a user class
    /// `L` that inherits from `base`.
    // Cost: O(m), m = classes in the MRO, times the MRO of `L` for each
    // parameterized user class in it.
    pub(crate) fn typed_container_parent(
        &self,
        class_name: &str,
        base: &str,
    ) -> Option<TypedContainerParent> {
        self.class_mro(class_name).iter().find_map(|class| {
            let (head, rest) = class.as_str().split_once('[')?;
            let arguments = rest.strip_suffix(']')?;
            let inherited = head == base;
            let types_elements = inherited
                || self.registry().classes.contains_key(head)
                    && self.class_mro(head).iter().any(|parent| parent.as_str() == base);
            types_elements.then(|| TypedContainerParent {
                arguments: arguments.to_string(),
                inherited,
            })
        })
    }
}

impl Interpreter {
    /// The parameterized `Array[T]` / `Hash[V, K]` that holds the elements of
    /// an instance of `class_key`. `base` is `Array` or `Hash`.
    // Cost: as `typed_container_parent`.
    pub(crate) fn parameterized_container_parent(
        &mut self,
        class_key: &str,
        base: &str,
    ) -> Option<Symbol> {
        let typed = self.types.typed_container_parent(class_key, base)?;
        Some(Symbol::intern(&format!("{base}[{}]", typed.arguments)))
    }

    /// Whether `value` is of a class like `L[Int]` (`class L is Array`), whose
    /// elements are typed without it being an `Array[Int]`.
    // Cost: as `typed_container_parent`.
    pub(crate) fn is_parameterized_user_container(&self, value: &Value) -> bool {
        let class = match value.view() {
            ValueView::Instance { class_name, .. } => class_name,
            ValueView::Package(name) => name,
            _ => return false,
        };
        ["Array", "Hash"].iter().any(|base| {
            self.types
                .typed_container_parent(class.as_str(), base)
                .is_some_and(|typed| !typed.inherited)
        })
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
            None => {
                let base = if self.types.class_mro(class_key).contains(&crate::sym!("Hash")) {
                    crate::sym!("Hash")
                } else {
                    crate::sym!("Map")
                };
                self.dispatch_new(Value::package(base), args)
            }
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
            ValueView::Package(name)
                if name
                    .as_str()
                    .split_once('[')
                    .is_none_or(|(head, _)| self.types.has_class(head)) =>
            {
                name
            }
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
