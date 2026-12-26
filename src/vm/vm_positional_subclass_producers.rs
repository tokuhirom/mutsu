//! Element producers inherited by native positional subclasses.

use super::vm_element_producers::ELEMENT_PRODUCERS;
use super::*;

impl Interpreter {
    /// What an `is Array` / `is List` instance answers itself rather than
    /// through its backing array: the methods that are `self` in rakudo, and
    /// the mutators, whose answer is the object (`push`) or an object of its
    /// class (`splice`). `None` leaves the call to the backing array. The
    /// caller has checked that the class does not override the method.
    // Cost: O(m) for the methods named here, m = classes in the MRO, plus the
    // mutation's own; O(1) for any other.
    pub(crate) fn positional_subclass_own_answer(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let itself = || Some(Ok(target.clone().deitemize_for_sigil_bind()));
        if args.is_empty() && matches!(method, "list" | "eager" | "cache") {
            return itself();
        }
        if args.is_empty() && method == "item" {
            return Some(Ok(target.clone().item()));
        }
        if args.is_empty()
            && let Some(count) = self.container_subclass_own_count(target, method)
        {
            return Some(count);
        }
        if !matches!(
            method,
            "List" | "push" | "append" | "prepend" | "unshift" | "splice"
        ) {
            return None;
        }
        let class = target.plain_instance_class()?;
        let is_array = self
            .types
            .class_mro(class.as_str())
            .contains(&crate::sym!("Array"));
        match (method, is_array) {
            ("List", false) if args.is_empty() => itself(),
            ("List", _) | (_, false) => None,
            _ => self.native_array_storage_base(target, method, args),
        }
    }

    /// The number an object of a class derived from `Array`, `List`, `Hash` or
    /// `Map` is, when the class declares `elems`: what that method counts,
    /// not the elements of the storage. `None` for any other method, and for a
    /// class without an `elems` of its own.
    // Cost: O(1) (one memoized method probe), plus the `elems` call.
    pub(crate) fn container_subclass_own_count(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !matches!(method, "Numeric" | "Int" | "Num" | "Rat" | "Real") {
            return None;
        }
        let class = target.plain_instance_class()?;
        if !self.has_user_method(class.as_str(), "elems") {
            return None;
        }
        let ValueView::Instance { attributes, .. } = target.view() else {
            return None;
        };
        if !attributes.contains_key(crate::symbol::wk::array_storage())
            && !attributes.contains_key(crate::symbol::wk::hash_storage())
        {
            return None;
        }
        Some(
            self.try_compiled_method_or_interpret(target.clone(), "elems", Vec::new())
                .and_then(|count| self.try_compiled_method_or_interpret(count, method, Vec::new())),
        )
    }

    /// Native positional subclasses share Array backing storage, but only an
    /// Array subclass may expose that storage's writable element cells. A List
    /// subclass delegates its methods to the same storage while retaining
    /// List's immutable item semantics.
    pub(crate) fn try_positional_subclass_element_producer(
        &mut self,
        class_name: &str,
        storage: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        if !self
            .types
            .mro_readonly(class_name)
            .iter()
            .any(|base| base == "Array")
        {
            return Ok(None);
        }
        self.try_element_container_producer(storage, method, args)
    }
}

impl crate::runtime::type_state::TypeState {
    /// A List subclass stores its elements in an Array-shaped slot. Present
    /// that slot as a List when an inherited element producer runs, so native
    /// dispatch preserves the subclass's immutable item semantics.
    pub(crate) fn positional_subclass_list_source(
        &self,
        class_name: &str,
        storage: &Value,
        method: &str,
    ) -> Option<Value> {
        if !ELEMENT_PRODUCERS.contains(&method) {
            return None;
        }
        let mro = self.mro_readonly(class_name);
        if mro.iter().any(|base| base == "Array") || !mro.iter().any(|base| base == "List") {
            return None;
        }
        match storage.view() {
            ValueView::Array(items, _) => Some(Value::array_with_kind(
                items.clone(),
                crate::value::ArrayKind::List,
            )),
            _ => None,
        }
    }
}
