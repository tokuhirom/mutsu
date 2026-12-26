//! An element store or step through an object whose class serves the subscript
//! with an `AT-KEY`/`AT-POS` of its own and has no `ASSIGN-KEY`/`ASSIGN-POS`
//! (#23408).
//!
//! rakudo assigns to what the accessor returned. An accessor that is not
//! `is rw` returned a value, so the assignment is refused in that value's
//! name, unless the value is itself a container that can be assigned to
//! (`method AT-POS($i) { @!rows }`, an Array).

use super::*;
use crate::opcode::compound_store_sites::CompoundStore;

impl Interpreter {
    /// Assign `value` to `held`, the answer of an accessor that is not rw.
    // Cost: O(n) for an Array/Hash, n = elements stored; else O(g), g = the
    // length of the refused value's gist.
    pub(crate) fn assign_to_accessor_value(
        &mut self,
        held: Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let held = held.deref_container();
        // An aggregate read out of a Scalar is itemized: that Scalar is what
        // the accessor did not hand out.
        if matches!(
            held.view(),
            ValueView::Scalar(_) | ValueView::Array(_, crate::value::ArrayKind::ItemArray)
        ) {
            return Err(self.assignment_ro_error_for(held.clone()).refusing(held));
        }
        // The value was itemized for an element slot; a whole-container store
        // takes its elements.
        let value = value.deitemize_element();
        if let Some(stored) = self.store_into_aggregate_lvalue(&held, value)? {
            return Ok(stored);
        }
        Err(self.assignment_ro_error_for(held.clone()).refusing(held))
    }

    /// `object{k} = value` (`object[k] = value`, one store for each of `keys`)
    /// through the object's `accessor`, which is not rw.
    // Cost: O(k) accessor calls, k = keys.
    pub(crate) fn assign_through_value_accessor(
        &mut self,
        object: &Value,
        accessor: &str,
        keys: &[Value],
        value: Value,
        slice: bool,
    ) -> Result<Value, RuntimeError> {
        let mut values = if slice {
            crate::runtime::value_to_list(&value)
        } else {
            vec![value]
        }
        .into_iter();
        let mut assigned = Vec::with_capacity(keys.len());
        for key in keys {
            let held =
                self.try_compiled_method_or_interpret(object.clone(), accessor, vec![key.clone()])?;
            assigned
                .push(self.assign_to_accessor_value(held, values.next().unwrap_or(Value::NIL))?);
        }
        Ok(if slice {
            Value::array(assigned)
        } else {
            assigned.pop().unwrap_or(Value::NIL)
        })
    }

    /// The accessor that serves `target`'s element steps: a plain user object
    /// (no inherited native storage) with an `AT-KEY`/`AT-POS` and no
    /// `ASSIGN-KEY`/`ASSIGN-POS`.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn step_accessor(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> Option<&'static str> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let (read, assign) = if is_positional {
            ("AT-POS", "ASSIGN-POS")
        } else {
            ("AT-KEY", "ASSIGN-KEY")
        };
        let class = class_name.as_str();
        (self.has_user_method_including_role(class, read)
            && !self.has_user_method_including_role(class, assign)
            && self.types.instance_is_plain_user_object(class))
        .then_some(read)
    }

    /// Whether `target` is an object whose class has no subscript method: a
    /// plain user object, an enum value, a routine, or one of the core classes
    /// that hold a single value.
    /// rakudo's `Any` answers its subscripts: no key, and itself at index 0.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn object_without_subscripts(&mut self, target: &Value) -> bool {
        let class_name = match target.view() {
            ValueView::Enum { .. } | ValueView::Sub(_) => return true,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return false,
        };
        let class = class_name.as_str();
        if matches!(
            class,
            "Instant" | "Duration" | "Date" | "DateTime" | "IO::Path" | "Version" | "Exception"
        ) {
            return true;
        }
        // Core classes that serve subscripts without a user method.
        const SUBSCRIPTED: &[&str] = &[
            "Match",
            "Stash",
            "PseudoStash",
            "CArray",
            "Uni",
            "Pair",
            "Range",
            "Iterable",
        ];
        self.types.instance_is_plain_user_object(class)
            && !self
                .types
                .class_mro(class)
                .iter()
                .any(|parent| SUBSCRIPTED.contains(&parent.as_str()))
            && ![
                "AT-KEY",
                "AT-POS",
                "ASSIGN-KEY",
                "ASSIGN-POS",
                "BIND-KEY",
                "BIND-POS",
            ]
            .iter()
            .any(|method| self.has_user_method_including_role(class, method))
    }

    /// The refusal of a key store into `element`, a defined value that is not
    /// Associative. `None` for anything else.
    // Cost: O(m), m = classes in an object's MRO; else O(1).
    pub(crate) fn element_key_store_refusal(&mut self, element: &Value) -> Option<RuntimeError> {
        let element = element.deref_container();
        let element = element.descalarize();
        if !crate::runtime::types::value_is_defined(element) {
            return None;
        }
        self.scalar_subscript_protocol_error(element, false)
    }

    /// "Type A does not support associative indexing."
    // Cost: O(1).
    pub(crate) fn no_associative_indexing(object: &Value) -> RuntimeError {
        RuntimeError::new(format!(
            "Type {} does not support associative indexing.",
            crate::runtime::utils::message_container_name(object)
                .unwrap_or_else(|| crate::value::types::what_type_name(object))
        ))
    }

    /// `$obj<k>++` and its kin on such an object: step the container the
    /// accessor returned, or refuse the bare value it returned, as the `++`
    /// routine does. `None` for any other target.
    // Cost: O(m) to decline, m = classes in the MRO; else one accessor call.
    pub(crate) fn step_through_accessor(
        &mut self,
        target: &Value,
        index: &Value,
        is_positional: bool,
        increment: bool,
        return_new: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(index) {
            return None;
        }
        let Some(read) = self.step_accessor(target, is_positional) else {
            return (!is_positional && self.object_without_subscripts(target))
                .then(|| Err(Self::no_associative_indexing(target)));
        };
        let index = match index.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            _ => index.clone(),
        };
        Some(self.step_accessor_answer(target.clone(), read, index, increment, return_new))
    }

    // Cost: one accessor call.
    fn step_accessor_answer(
        &mut self,
        target: Value,
        read: &str,
        index: Value,
        increment: bool,
        return_new: bool,
    ) -> Result<Value, RuntimeError> {
        let location = self.try_compiled_method_or_interpret(target, read, vec![index])?;
        let held = if location.is_proxy_value() {
            self.auto_fetch_proxy(&location)?
        } else {
            location.deref_container()
        };
        let effective = Self::normalize_incdec_source(
            if held.is_nil() || !crate::runtime::types::value_is_defined(&held) {
                Value::int(0)
            } else {
                held.clone()
            },
        );
        let stepped = if increment {
            self.increment_value_smart(&effective)?
        } else {
            self.decrement_value_smart(&effective)?
        };
        match self.assign_lvalue_container(&location, stepped.clone()) {
            Some(stored) => {
                stored?;
                Ok(if return_new { stepped } else { effective })
            }
            None => {
                let op = CompoundStore::step(!return_new, increment).step_routine();
                Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        op.unwrap_or_default(),
                        Some(&held),
                    ),
                )
            }
        }
    }

    /// Whether the element store at `ip` is a compiler's write-back
    /// (`$obj[0].name = v` stores the element again after the method wrote it)
    /// that a plain user object has no use for: the element was changed in
    /// place, and the program wrote no assignment to the subscript.
    // Cost: O(1) for a chunk without marked sites; else O(log s + m),
    // s = marked sites, m = classes in the MRO.
    pub(super) fn write_back_is_settled(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        slot: Option<u32>,
        is_positional: bool,
    ) -> bool {
        if code.compound_store_sites.is_empty()
            || code.compound_store_at(ip) != Some(CompoundStore::WriteBack)
        {
            return false;
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let name_sym = code.const_sym(name_idx);
        let Some(target) = self
            .gate_local_slot_value_at(code, slot, name)
            .or_else(|| self.get_env_with_main_alias_sym(name, name_sym))
        else {
            return false;
        };
        let target = target.deref_container();
        let target = target.descalarize();
        let Some(read) = self.step_accessor(target, is_positional) else {
            return self.object_without_subscripts(target);
        };
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        !self.class_method_is_rw_capable(class_name.as_str(), read)
    }
}
