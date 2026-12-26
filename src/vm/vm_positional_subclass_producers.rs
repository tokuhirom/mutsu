//! Element producers inherited by native positional subclasses.

use super::vm_element_producers::ELEMENT_PRODUCERS;
use super::*;

impl Interpreter {
    /// `.list`, `.eager` and `.cache` of an `is Array` / `is List` instance:
    /// the instance itself, as each of them answers `self` in rakudo. The
    /// caller has checked that the class does not override the method.
    // Cost: O(1).
    pub(crate) fn positional_subclass_as_list(
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        (args.is_empty() && matches!(method, "list" | "eager" | "cache"))
            .then(|| target.clone().deitemize_for_sigil_bind())
    }

    /// `.Numeric`, `.Int`, `.end` ... of an instance of a class derived from
    /// `Array`, `List` or `Hash` that has its own `elems`: rakudo's ask that
    /// method, not the storage. `None` for any other call.
    // Cost: O(1), plus the `elems` call.
    pub(crate) fn number_by_own_elems(
        &mut self,
        target: &Value,
        class_name: &str,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !args.is_empty()
            || !matches!(method, "Numeric" | "Int" | "Num" | "Real" | "Rat" | "end")
            || !self.has_user_method(class_name, "elems")
        {
            return None;
        }
        let caller_code = self.current_code;
        let elems = self.try_compiled_method_or_interpret(target.clone(), "elems", vec![]);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        Some(elems.and_then(|elems| match method {
            "end" => Ok(crate::builtins::arith::arith_sub(elems, Value::int(1))),
            _ => self.try_compiled_method_or_interpret(elems, method, vec![]),
        }))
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
