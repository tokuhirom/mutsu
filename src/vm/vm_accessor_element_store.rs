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

/// Where a modification of an object's element writes.
enum ElementHome {
    /// Into what this accessor answers.
    Accessor(&'static str),
    /// Into the inherited Array or Hash.
    Storage(Value),
}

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
            ValueView::Scalar(_)
                | ValueView::Array(
                    _,
                    crate::value::ArrayKind::ItemArray | crate::value::ArrayKind::ItemShaped
                )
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
            if slice && accessor == "AT-POS" && !held.is_container_ref() && !held.is_proxy_value() {
                return Err(RuntimeError::new("Cannot assign to an immutable value"));
            }
            assigned
                .push(self.assign_to_accessor_value(held, values.next().unwrap_or(Value::NIL))?);
        }
        Ok(if slice {
            Value::array(assigned)
        } else {
            assigned.pop().unwrap_or(Value::NIL)
        })
    }

    /// Whether the `accessor` (`AT-KEY`, `AT-POS`) of the object `target` hands
    /// out values: the class declares it, not `is rw`, and does not forward it
    /// to an attribute (`handles <AT-KEY>`), whose own accessor would answer.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn accessor_answers_values(&mut self, target: &Value, accessor: &str) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let class = class_name.as_str();
        if self.class_method_is_rw_capable(class, accessor) {
            return false;
        }
        let mro = self.types.class_mro(class);
        mro.iter().any(|class| {
            self.types
                .registry()
                .user_method_overloads(class.as_str(), accessor)
                .is_some_and(|defs| defs.iter().any(|def| def.delegation.is_none()))
        })
    }

    /// The accessor that serves `target`'s element steps: a user object with an
    /// `AT-KEY`/`AT-POS` (one with inherited native storage only when that
    /// accessor is not rw, and so answers no container). `++`, `OP=` and
    /// a list assignment write into what it answers, whether or not the class
    /// has an `ASSIGN-KEY`/`ASSIGN-POS`: only `$o{k} = v` calls those.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn step_accessor(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> Option<&'static str> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let read = if is_positional { "AT-POS" } else { "AT-KEY" };
        let class = class_name.as_str();
        (self.has_user_method_including_role(class, read)
            && (self.types.instance_is_plain_user_object(class)
                || !self.class_method_is_rw_capable(class, read)))
        .then_some(read)
    }

    /// [`Self::step_accessor`] of an object that has no
    /// `ASSIGN-KEY`/`ASSIGN-POS`: its accessor serves every store.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn sole_store_accessor(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> Option<&'static str> {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !self
            .types
            .instance_is_plain_user_object(class_name.as_str())
        {
            return None;
        }
        let read = self.step_accessor(target, is_positional)?;
        (!self.object_has_assign_method(target, is_positional)).then_some(read)
    }

    // Cost: O(m), m = classes in the MRO.
    fn object_has_assign_method(&mut self, target: &Value, is_positional: bool) -> bool {
        let assign = if is_positional {
            "ASSIGN-POS"
        } else {
            "ASSIGN-KEY"
        };
        matches!(target.view(), ValueView::Instance { class_name, .. }
            if self.has_user_method_including_role(class_name.as_str(), assign))
    }

    /// Assign `value` to the elements `idx` of `object` (each taking the next
    /// value when `idx` is a slice), writing into what `accessor` answers for
    /// each: a container is written, a bare value refuses.
    // Cost: O(k) accessor calls, k = keys.
    pub(crate) fn store_into_accessor_answers(
        &mut self,
        object: &Value,
        accessor: &str,
        idx: &Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(keys) = crate::vm::vm_subscript_protocol::slice_subscript_keys(idx) else {
            return self.store_into_accessor_answer(object, accessor, idx.clone(), value);
        };
        let mut values = crate::runtime::value_to_list(&value).into_iter();
        // Every element is asked for before the first is written.
        let mut answers = Vec::with_capacity(keys.len());
        for key in keys {
            answers.push(self.try_compiled_method_or_interpret(
                object.clone(),
                accessor,
                vec![key],
            )?);
        }
        let mut assigned = Vec::with_capacity(answers.len());
        for held in answers {
            let value = values.next().unwrap_or(Value::NIL);
            assigned.push(self.store_into_answer(held, value)?);
        }
        Ok(Value::array(assigned))
    }

    // Cost: one accessor call, plus O(n) when it answers an Array/Hash,
    // n = elements stored.
    fn store_into_accessor_answer(
        &mut self,
        object: &Value,
        accessor: &str,
        key: Value,
        value: Value,
    ) -> Result<Value, RuntimeError> {
        let key = match key.view() {
            ValueView::Array(items, kind) if items.len() == 1 && !kind.is_itemized() => {
                items[0].clone()
            }
            _ => key,
        };
        let held = self.try_compiled_method_or_interpret(object.clone(), accessor, vec![key])?;
        self.store_into_answer(held, value)
    }

    /// Assign `value` to `held`, what an accessor answered.
    // Cost: O(1), or O(n) for an Array/Hash, n = elements stored.
    fn store_into_answer(&mut self, held: Value, value: Value) -> Result<Value, RuntimeError> {
        match self.assign_lvalue_container(&held, value.clone()) {
            Some(stored) => stored,
            None => self.assign_to_accessor_value(held, value),
        }
    }

    /// The store of a read-modify-write (`$o<k> += 1`), of a list
    /// assignment's element, or of a positional slice, which goes through
    /// `AT-POS` in rakudo, into an object that has its own
    /// `ASSIGN-KEY`/`ASSIGN-POS` beside its accessor. `None` for any other
    /// store, which the ordinary path serves.
    // Cost: O(1) for one element in a chunk without marked sites; else O(log s + m) to
    // decline, s = marked sites, m = classes in the MRO.
    pub(super) fn compound_store_through_accessor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        (name_idx, slot): (u32, Option<u32>),
        is_positional: bool,
        index_first: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let site = self.element_write_at(code, ip);
        if site.is_none() {
            let at = self.stack.len().checked_sub(1 + usize::from(index_first))?;
            if !is_positional
                || !crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(&self.stack[at])
                || self.user_operator_decides_slices()
            {
                return None;
            }
        }
        let target = self.element_store_root(code, name_idx, slot)?;
        let target = target.descalarize();
        let Some(home) = self.modified_element_home(target, is_positional) else {
            // The accessor of a class without `ASSIGN-KEY`, which has been asked.
            let read = if is_positional { "AT-POS" } else { "AT-KEY" };
            let at = self.stack.len().checked_sub(1 + usize::from(index_first))?;
            let idx = self.stack[at].clone();
            let held = (site == Some(CompoundStore::Update))
                .then(|| self.take_element_read(code, ip, target, &idx))
                .flatten()
                .filter(|held| {
                    held.is_container_ref()
                        || held.is_proxy_value()
                        || matches!(held.view(), ValueView::HashEntryRef { .. })
                        || self.accessor_answers_values(target, read)
                })?;
            let (value, _) = self.pop_store_operands(index_first)?;
            return Some(self.store_into_answer(held, value).map(|stored| {
                self.apply_pending_rw_writeback(code);
                self.stack.push(stored);
            }));
        };
        let (value, idx) = self.pop_store_operands(index_first)?;
        Some(self.run_store_into_accessor(code, ip, target, (home, is_positional), idx, value))
    }

    /// The value and the index of a named element store, off the stack.
    // Cost: O(1).
    fn pop_store_operands(&mut self, index_first: bool) -> Option<(Value, Value)> {
        let top = self.stack.pop()?;
        let below = self.stack.pop()?;
        Some(if index_first {
            (top, below)
        } else {
            (below, top)
        })
    }

    /// [`Self::compound_store_through_accessor`] for the store of a nested
    /// element (`@c[0]<k> += 1`, `@c[0]<k>++`), and for a positional slice of
    /// such an object, which goes through `AT-POS` in rakudo.
    /// Stack: `[value, outer index, inner index]`.
    // Cost: O(1) for an unmarked store of one element; else as
    // `compound_store_through_accessor`, plus one element read.
    pub(super) fn nested_store_through_accessor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        (name_idx, slot): (u32, Option<u32>),
        outer_positional: bool,
        inner_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let base = self.stack.len().checked_sub(3)?;
        if !(self.modifies_element(code, ip)
            || outer_positional
                && crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(
                    &self.stack[base + 1],
                )
                && !self.user_operator_decides_slices())
        {
            return None;
        }
        let root = self.element_store_root(code, name_idx, slot)?;
        let inner = match self.stack[base + 2].view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            _ => self.stack[base + 2].clone(),
        };
        let inner = inner.to_string_value();
        let element = {
            let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(&root);
            crate::vm::vm_var_assign_bind_path::subscript_peek_step(
                &root,
                &inner,
                inner_positional,
            )?
        };
        let element = element.deref_container();
        let object = element.descalarize();
        let home = self.modified_element_home(object, outer_positional)?;
        self.stack.pop();
        let idx = self.stack.pop()?;
        let value = self.stack.pop()?;
        Some(self.run_store_into_accessor(code, ip, object, (home, outer_positional), idx, value))
    }

    /// [`Self::compound_store_through_accessor`] for a computed target
    /// (`(f()<k>, $y) = 3, 4`). Stack: `[target, index, value]`.
    // Cost: as `compound_store_through_accessor`.
    pub(super) fn computed_store_through_accessor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        if !self.modifies_element(code, ip) {
            return None;
        }
        let base = self.stack.len().checked_sub(3)?;
        let target = self.stack[base].deref_container();
        let target = target.descalarize();
        let home = self.modified_element_home(target, is_positional)?;
        let value = self.stack.pop()?;
        let idx = self.stack.pop()?;
        self.stack.pop();
        Some(self.run_store_into_accessor(code, ip, target, (home, is_positional), idx, value))
    }

    /// How the store at `ip` writes the container of its element; `None` for a
    /// plain assignment, a step and a compiler's write-back.
    // Cost: O(log s), s = marked sites in the chunk.
    pub(super) fn element_write_at(&self, code: &CompiledCode, ip: usize) -> Option<CompoundStore> {
        if code.compound_store_sites.is_empty() {
            return None;
        }
        code.compound_store_at(ip)
            .filter(|site| matches!(site, CompoundStore::Modify | CompoundStore::Update))
    }

    /// Whether the store at `ip` modifies the element it read, or is a list
    /// assignment's.
    // Cost: O(log s), s = marked sites in the chunk.
    fn modifies_element(&self, code: &CompiledCode, ip: usize) -> bool {
        !code.compound_store_sites.is_empty()
            && code
                .compound_store_at(ip)
                .is_some_and(|site| site != CompoundStore::WriteBack)
    }

    /// Where a modification of an element of `object` writes, when that is not
    /// where the ordinary store goes: `object` has an `ASSIGN-KEY`/`ASSIGN-POS`,
    /// which only a plain assignment calls, or inherits native storage that its
    /// own accessor hides.
    // Cost: O(m), m = classes in the MRO.
    fn modified_element_home(
        &mut self,
        object: &Value,
        is_positional: bool,
    ) -> Option<ElementHome> {
        let ValueView::Instance { class_name, .. } = object.view() else {
            return None;
        };
        let class = class_name.as_str();
        let has_assign = self.object_has_assign_method(object, is_positional);
        if !has_assign && self.types.instance_is_plain_user_object(class) {
            return None;
        }
        if let Some(read) = self.step_accessor(object, is_positional) {
            return Some(ElementHome::Accessor(read));
        }
        // The accessor of a class with native storage, which is rw.
        let read = if is_positional { "AT-POS" } else { "AT-KEY" };
        if self.has_user_method_including_role(class, read) {
            return Some(ElementHome::Accessor(read));
        }
        if !has_assign {
            return None;
        }
        crate::vm::vm_storage_backed_instance::storage_backed_write_target(object, is_positional)
            .map(ElementHome::Storage)
    }

    // Cost: as `store_into_accessor_answers`.
    fn run_store_into_accessor(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        object: &Value,
        (home, is_positional): (ElementHome, bool),
        idx: Value,
        value: Value,
    ) -> Result<(), RuntimeError> {
        let idx = if is_positional {
            self.accessor_index(idx, object)
        } else {
            idx
        };
        match home {
            ElementHome::Accessor(read) => {
                let found = (self.element_write_at(code, ip) == Some(CompoundStore::Update))
                    .then(|| self.take_element_read(code, ip, object, &idx))
                    .flatten();
                let stored = match found {
                    Some(held) => self.store_into_answer(held, value)?,
                    None => self.store_into_accessor_answers(object, read, &idx, value)?,
                };
                self.apply_pending_rw_writeback(code);
                self.stack.push(stored);
                Ok(())
            }
            ElementHome::Storage(storage) => {
                self.stack.push(storage);
                self.stack.push(idx);
                self.stack.push(value);
                self.exec_index_assign_generic_op(code, is_positional)
            }
        }
    }

    /// `($obj.attr<k>) = value`, for `object`, the value of `$obj.attr`: writes
    /// the container that the object's own accessor answers. `Ok(None)` when
    /// the element is in the inherited Array or Hash, which the caller writes
    /// without the object's `ASSIGN-KEY`; `None` for an object whose ordinary
    /// store writes the container.
    // Cost: as `store_into_accessor_answers`.
    pub(crate) fn store_into_element_container(
        &mut self,
        object: &Value,
        idx: &Value,
        value: &Value,
        is_positional: bool,
    ) -> Option<Result<Option<Value>, RuntimeError>> {
        let object = object.deref_container();
        let object = object.descalarize();
        Some(match self.modified_element_home(object, is_positional)? {
            ElementHome::Accessor(read) => self
                .store_into_accessor_answers(object, read, idx, value.clone())
                .map(Some),
            ElementHome::Storage(_) => Ok(None),
        })
    }

    /// The value of the variable a named element store writes into.
    // Cost: O(1) avg.
    fn element_store_root(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> Option<Value> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let attribute = name
            .starts_with('!')
            .then(|| self.read_self_attr_cell(name))
            .flatten();
        attribute
            .or_else(|| self.gate_local_slot_value_at(code, slot, name))
            .or_else(|| self.get_env_with_main_alias_sym(name, code.const_sym(name_idx)))
            .map(|target| target.deref_container())
    }

    /// Whether `target` is an object whose class has no method for a `[ ]`
    /// subscript, or for a `{ }` one where `is_positional` is false: a
    /// plain user object, an enum value, a routine, or one of the core classes
    /// that hold a single value.
    /// rakudo's `Any` answers its subscripts: no key, and itself at index 0.
    // Cost: O(m), m = classes in the MRO.
    pub(crate) fn object_without_subscripts(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> bool {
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
        ];
        self.types.instance_is_plain_user_object(class)
            && !self
                .types
                .class_mro(class)
                .iter()
                .any(|parent| SUBSCRIPTED.contains(&parent.as_str()))
            && !(if is_positional {
                ["AT-POS", "ASSIGN-POS", "BIND-POS"]
            } else {
                ["AT-KEY", "ASSIGN-KEY", "BIND-KEY"]
            })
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
            crate::runtime::utils::got_type_name(object)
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
            return (!is_positional && self.object_without_subscripts(target, false))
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
        let Some(target) = self.element_store_root(code, name_idx, slot) else {
            return false;
        };
        let target = target.descalarize();
        let Some(read) = self.step_accessor(target, is_positional) else {
            return self.object_without_subscripts(target, is_positional);
        };
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        self.object_has_assign_method(target, is_positional)
            || !self.class_method_is_rw_capable(class_name.as_str(), read)
    }
}
