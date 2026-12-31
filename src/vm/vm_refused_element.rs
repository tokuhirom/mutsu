//! The refusal of a write to an element without a container, worded by what
//! wrote it (#23158; see `mutsu_core`'s `opcode/compound_store_sites.rs`).

use super::*;

impl Interpreter {
    /// The error of a store to an element that holds the bare value `held`:
    /// `infix:<=>`'s, which [`Self::worded_store_result`] rewords for a
    /// read-modify-write.
    // Cost: O(1).
    pub(crate) fn refuse_element_store(held: Value) -> RuntimeError {
        RuntimeError::immutable_value().refusing(held)
    }

    /// The error of a store to `list[index]`, an element without a container:
    /// the store names the immutable `list` itself, or, for a slice, the bare
    /// value `infix:<=>` was given.
    // Cost: O(g + k), g = length of the list's gist, k = indices of a slice.
    pub(super) fn refuse_list_store(&mut self, list: &Value, index: &Value) -> RuntimeError {
        self.stack.push(list.clone());
        self.stack.push(index.clone());
        let read = self.exec_index_op_with_positional(true);
        let held = self.stack.pop().unwrap_or(Value::NIL).deref_container();
        let held = if read.is_ok() { held } else { Value::NIL };
        if crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(index) {
            let first = crate::runtime::value_to_list(&held).into_iter().next();
            return Self::refuse_element_store(first.unwrap_or(Value::NIL).into_deref());
        }
        let list = crate::vm::vm_element_reference::list_as_read(list);
        RuntimeError::assignment_ro_value(list).refusing(held)
    }

    /// An element store answers its element, an item: a lazy list on top of
    /// the stack is marked as one, so that a later sink leaves it alone.
    // Cost: O(1).
    fn itemize_stored_lazy_list(&mut self) {
        let Some(top) = self.stack.last_mut() else {
            return;
        };
        if !top.is_lazy_list_value() {
            return;
        }
        let item = match top.view() {
            ValueView::LazyList(list) if !list.is_itemized() => {
                Value::lazy_list(crate::gc::Gc::new(list.with_itemized()))
            }
            _ => return,
        };
        *top = item;
    }

    /// `result` of the element store at `ip`: a refused element is named when
    /// the store is a read-modify-write's (`@a[0] += 1`), and is the argument
    /// no candidate takes when it is a step's (`@a[0][1]++`).
    // Cost: O(1) on success; else O(log s), s = marked sites, plus the
    // element's `.gist`.
    pub(super) fn worded_store_result(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        result: Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let Err(mut err) = result else {
            self.itemize_stored_lazy_list();
            if let Some(bound) = self.topic_state.bound_missing_element.take() {
                self.settle_self_bound_element(&bound)?;
            }
            return Ok(());
        };
        let Some(site) = code.compound_store_at(ip) else {
            err.take_refused_element();
            return Err(err);
        };
        let Some(held) = err.take_refused_element() else {
            return Err(err);
        };
        // `OP=` and `.=` assign to what the subscript answers, and an Array or
        // a Hash in that place is a container itself.
        if site == crate::opcode::compound_store_sites::CompoundStore::Update
            && let Some(value) = err.take_refused_store()
            && let value = Self::update_of_aggregate(&held, value)
            && let Some(stored) = self.store_into_aggregate_lvalue(&held, value)?
        {
            self.stack.push(stored);
            return Ok(());
        }
        // An accessor that is not rw refuses the write-back too, but the program
        // assigned nothing to it.
        if site == crate::opcode::compound_store_sites::CompoundStore::WriteBack {
            self.stack.push(held);
            return Ok(());
        }
        Err(match site.step_routine() {
            Some(op) => {
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(op, Some(&held))
            }
            None => self.assignment_ro_error_for(held),
        })
    }

    /// What `OP=` or `.=` stores into the Array or Hash `held`: a list, and
    /// `held` in it is no item (`%h<a> ,= (b => 2)` of a bound `%h<a>`).
    // Cost: O(1); O(n) for a List of n items.
    fn update_of_aggregate(held: &Value, value: Value) -> Value {
        let value = value.deitemize_element();
        let is_held = |item: &Value| {
            let item = item.deref_container();
            item.descalarize().same_binding(held)
        };
        match value.view() {
            ValueView::Array(items, crate::value::ArrayKind::List) if items.iter().any(is_held) => {
                let items = items.iter().map(|item| {
                    if is_held(item) {
                        held.clone().deitemize_element()
                    } else {
                        item.clone()
                    }
                });
                Value::array(items.collect())
            }
            _ => value,
        }
    }

    /// The value of `container[index]` when that element has no container for
    /// `++` to write: a bare value of a List, a Map or a Range, or an absent
    /// element of one (`Nil`). `None` for any other container.
    // Cost: O(1), plus one element read for a Range.
    pub(super) fn immutable_container_element(
        &mut self,
        container: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        if crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(index) {
            return None;
        }
        match container.descalarize().view() {
            ValueView::Array(items, kind) if is_positional && kind.is_immutable_list() => {
                let i = crate::vm::vm_var_multidim_helpers::index_to_usize(index)?;
                match items.get(i) {
                    None => Some(Value::NIL),
                    Some(slot) => match slot.view() {
                        ValueView::ContainerRef(cell) if cell.is_readonly() => Some(cell.load()),
                        ValueView::ContainerRef(_)
                        | ValueView::Scalar(_)
                        | ValueView::Proxy { .. } => None,
                        _ => Some(slot.clone()),
                    },
                }
            }
            ValueView::Hash(map) if !is_positional && container.is_immutable_map() => {
                match map.get(&index.to_string_value()) {
                    None => Some(Value::NIL),
                    Some(slot) => match slot.view() {
                        ValueView::ContainerRef(cell) if !cell.is_readonly() => None,
                        ValueView::Proxy { .. } => None,
                        _ => Some(slot.deref_container()),
                    },
                }
            }
            ValueView::Capture { positional, named } => {
                let slot = if is_positional {
                    positional.get(crate::vm::vm_var_multidim_helpers::index_to_usize(index)?)
                } else {
                    named.get(&index.to_string_value())
                };
                match slot {
                    None => Some(Value::NIL),
                    Some(slot)
                        if slot.is_container_ref()
                            || slot.is_varref()
                            || slot.is_proxy_value()
                            || matches!(slot.view(), ValueView::HashEntryRef { .. }) =>
                    {
                        None
                    }
                    Some(slot) => Some(slot.clone()),
                }
            }
            _ if is_positional && container.descalarize().is_range() => self
                .refuse_list_store(container.descalarize(), index)
                .take_refused_element(),
            _ => None,
        }
    }

    /// `.=` on a topic that is an Array or a Hash itself (`given @a { .=reverse }`,
    /// `for @a, @b { .=sort }`), the method's result on the stack: a list
    /// assignment to it. `false`, with nothing changed, for any other topic.
    // Cost: O(n), n = elements stored; O(1) for another topic.
    pub(super) fn topic_aggregate_dot_assign(&mut self) -> Result<bool, RuntimeError> {
        let Some(topic) = self.env().get("_") else {
            return Ok(false);
        };
        let topic = topic.deref_container().into_descalarized();
        let is_container = match topic.view() {
            ValueView::Array(_, kind) => kind.is_real_array() && !kind.is_itemized(),
            ValueView::Hash(_) => !topic.is_immutable_map() && !topic.hash_is_itemized(),
            _ => false,
        };
        if !is_container {
            return Ok(false);
        }
        let Some(result) = self.stack.pop() else {
            return Ok(false);
        };
        match self.store_into_aggregate_lvalue(&topic, result.clone().deitemize_element())? {
            Some(stored) => {
                self.stack.push(stored);
                Ok(true)
            }
            None => {
                self.stack.push(result);
                Ok(false)
            }
        }
    }

    /// `.=` on a topic that is a bare value, the method's result on the stack:
    /// a List's STORE writes the containers it holds and refuses at the first
    /// element without one; any other value is refused itself.
    // Cost: O(e), e = elements of a List topic, plus a refused value's `.gist`.
    pub(super) fn exec_topic_value_dot_assign(&mut self) -> Result<(), RuntimeError> {
        let result = self.stack.pop().unwrap_or(Value::NIL);
        let topic = self
            .env()
            .get("_")
            .cloned()
            .unwrap_or(Value::NIL)
            .deref_container();
        let ValueView::Array(slots, crate::value::ArrayKind::List) = topic.view() else {
            return Err(self.assignment_ro_error_for(topic));
        };
        let slots: Vec<Value> = slots.iter().cloned().collect();
        // Read every item before the first write: the result may hold the
        // topic's own containers (`.=reverse`).
        let items: Vec<Value> = crate::runtime::value_to_list(&result)
            .into_iter()
            .map(Value::into_deref)
            .collect();
        let mut items = items.into_iter();
        for slot in slots {
            let item = items.next().unwrap_or(Value::NIL);
            match slot.view() {
                ValueView::ContainerRef(cell) if !cell.is_readonly() => {
                    let item = self.coerce_container_cell_store(&cell, item)?;
                    Value::store_through_cell(&cell, &item);
                }
                _ => return Err(self.assignment_ro_error_for(slot.deref_container())),
            }
        }
        self.stack.push(topic);
        Ok(())
    }

    /// The first bare value among the elements of `operand`, which a hyper
    /// assignment (`@a >>+=>> 1`, `@a>>++`) is about to write.
    // Cost: O(1) in the common program (one flag load); else O(e), e =
    // elements.
    pub(crate) fn first_bare_element(operand: &Value) -> Option<Value> {
        if !crate::value::readonly_cells_possible() {
            return None;
        }
        let held = |element: &Value| match element.view() {
            ValueView::ContainerRef(cell) if cell.is_readonly() => Some(cell.load()),
            _ => None,
        };
        let operand = operand.deref_container();
        match operand.descalarize().view() {
            ValueView::Array(items, _) => items.iter().find_map(held),
            ValueView::Hash(map) => map.map.values().find_map(held),
            _ => None,
        }
    }

    /// Refuse the hyper method call at `ip` when it writes the elements of its
    /// invocant (`@a>>++`, `@a>>.=succ`) and one of them is a bare value.
    // Cost: as `first_bare_element`.
    pub(super) fn refuse_bare_hyper_target(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        name_idx: u32,
        arity: u32,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let steps = matches!(
            name,
            "postfix:<++>" | "postfix:<-->" | "prefix:<++>" | "prefix:<-->"
        );
        if !steps && !code.compound_store_at(ip).is_some() {
            return Ok(());
        }
        let Some(target) = self
            .stack
            .len()
            .checked_sub(arity as usize + 1)
            .map(|at| &self.stack[at])
        else {
            return Ok(());
        };
        match Self::first_bare_element(target) {
            Some(held) if steps => {
                Err(crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(name, Some(&held)))
            }
            Some(held) => Err(self.assignment_ro_error_for(held)),
            None => Ok(()),
        }
    }
}
