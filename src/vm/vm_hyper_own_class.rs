//! Hyper operators over an object of a class that inherits from `Array`,
//! `List`, `Hash` or `Map` (`class P is Array { }; P.new(1, 2)>>.succ`).
//!
//! Such an object is hypered as the elements it stores, whatever methods its
//! class declares, and the answer is an object of the same class, as rakudo
//! makes it (`nqp::create(self)`): the attributes of the object are not copied.

use super::*;
use crate::value::ArrayKind;

impl Interpreter {
    /// `value` when it is such an object, out of any container it sits in.
    // Cost: O(1).
    pub(crate) fn hyper_container_object(value: &Value) -> Option<Value> {
        let held = match value.view() {
            ValueView::Instance { .. } => value.clone(),
            ValueView::ContainerRef(_) | ValueView::Scalar(_) => {
                value.deref_container().descalarize().clone()
            }
            _ => return None,
        };
        crate::vm::vm_storage_backed_instance::backing_container(&held).map(|_| held)
    }

    /// The Array, List or Hash whose elements a hyper over `object` walks. It
    /// shares them with the object, so a step (`>>++`) is seen there.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn hyper_container_elements(&mut self, object: &Value) -> Option<Value> {
        let storage = crate::vm::vm_storage_backed_instance::backing_container(object)?;
        let storage = storage.deref_container().descalarize().clone();
        Some(match storage.view() {
            ValueView::Array(items, _) if !self.hyper_object_is_array(object) => {
                Value::array_with_kind(items.clone(), ArrayKind::List)
            }
            _ => storage.deitemize_element(),
        })
    }

    /// Whether the class of `object` inherits from `Array`.
    // Cost: O(m), m = classes in the MRO.
    fn hyper_object_is_array(&mut self, object: &Value) -> bool {
        let ValueView::Instance { class_name, .. } = object.view() else {
            return false;
        };
        self.types
            .class_mro(class_name.as_str())
            .contains(&crate::sym!("Array"))
    }

    /// The answer of a hyper over `object` whose elements gave `answer`: an
    /// object of its class. A nodal method, and results an `Array[T]` cannot
    /// hold, give a plain List.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn hyper_answer_of_class(
        &mut self,
        object: &Value,
        answer: Value,
        nodal: bool,
    ) -> Value {
        let ValueView::Instance { class_name, .. } = object.view() else {
            return answer;
        };
        let storage = match answer.view() {
            ValueView::Hash(_) => crate::symbol::wk::hash_storage(),
            ValueView::Array(_, kind)
                if !nodal && kind.is_real_array() == self.hyper_object_is_array(object) =>
            {
                crate::symbol::wk::array_storage()
            }
            _ => return answer,
        };
        let mut attributes = std::collections::HashMap::new();
        attributes.insert(storage.to_string(), answer.deitemize_element());
        Value::make_instance(class_name, attributes)
    }

    /// The operand of a hyper prefix (`-«$o`) as a List, when it is an object
    /// that is `Positional` or `Iterable`. `None` for any other operand.
    // Cost: O(1) type checks, plus the `.list` or the `iterator` calls.
    pub(crate) fn hyper_unary_object_list(
        &mut self,
        operand: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let object = operand.deref_container();
        let object = object.descalarize();
        let items = if self.is_positional_non_iterable_instance(object) {
            let list = self.try_compiled_method_or_interpret(object.clone(), "list", vec![])?;
            crate::runtime::value_to_list(&list)
        } else if matches!(
            object.view(),
            ValueView::Instance { .. } | ValueView::Mixin(..)
        ) && let Some(items) = self.try_iterable_instance_items(object)?
        {
            items
        } else {
            return Ok(None);
        };
        Ok(Some(Value::array_with_kind(
            Value::array_arc(items),
            ArrayKind::List,
        )))
    }

    /// `operand`, an object that is one item, as the value the prefix operator
    /// `routine` works on: what its own `Numeric`, `Str` or `Bool` answers.
    // Cost: O(1) for a value that is no object, else a dispatch and that method.
    pub(crate) fn hyper_prefix_item(
        &mut self,
        routine: &str,
        operand: Value,
    ) -> Result<Value, RuntimeError> {
        // (An element of `($x, 1)` is the container of `$x`.)
        let bare = operand.deref_container();
        if !matches!(bare.view(), ValueView::Instance { .. }) {
            return Ok(operand);
        }
        let operand = bare.clone();
        // An operator of the program for this operand takes the object itself.
        let declared = self
            .resolve_function_with_types(routine, std::slice::from_ref(&operand))
            .ok()
            .flatten();
        if declared.is_some() {
            return Ok(operand);
        }
        let op = routine
            .strip_prefix("prefix:<")
            .and_then(|op| op.strip_suffix('>'));
        match op.unwrap_or(routine) {
            "-" | "+" => {
                self.require_instance_number(&operand, "Numeric")?;
                self.coerce_infix_operand_numeric(operand)
            }
            "~" => self.try_compiled_method_or_interpret(operand, "Str", vec![]),
            "?" | "!" => self.try_compiled_method_or_interpret(operand, "Bool", vec![]),
            _ => Ok(operand),
        }
    }
}
