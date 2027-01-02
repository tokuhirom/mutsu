//! Element stores into a `Slip`, and slice stores into any immutable list
//! (#23277).
//!
//! A `Slip` is a `List` that flattens into the list around it, and its
//! elements are stored to as a `List`'s are: through the container the element
//! has of its own (`my $s = @a.Slip; $s[0] = 7` sets `@a[0]`), and refused
//! when it has none. The stores are written for the storage of a `List`, so
//! each of them runs on a `List` of the Slip's own elements. The two share
//! every element container, and a `List` store changes nothing else, so the
//! Slip needs no write-back. What the store refuses is worded for the Slip.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::value::{ArrayKind, RuntimeError, SeqBody, SeqView, Value, ValueView};

/// A `List` holding the elements of the Slip `value` (or of the Slip in the
/// container `value`); `None` for any other value.
// Cost: O(1) for another value, O(n) for a Slip, n = its elements.
pub(crate) fn slip_as_list(value: &Value) -> Option<Value> {
    match value.descalarize().view() {
        ValueView::Slip(items) => Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(items.to_vec())),
            ArrayKind::List,
        )),
        ValueView::ContainerRef(cell) => {
            let held = cell.load();
            matches!(held.descalarize().view(), ValueView::Slip(_)).then(|| slip_as_list(&held))?
        }
        _ => None,
    }
}

/// A `List` holding the elements of the Seq `value` (or of the Seq in the
/// container `value`), when all of them are read already.
// Cost: O(1) for another value, O(n) for a Seq, n = its elements.
fn seq_as_list(value: &Value) -> Option<Value> {
    match value.descalarize().view() {
        ValueView::Seq(body) if !body.is_lazy() => Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(body.to_vec())),
            ArrayKind::List,
        )),
        ValueView::ContainerRef(cell) => {
            let held = cell.load();
            matches!(held.descalarize().view(), ValueView::Seq(_)).then(|| seq_as_list(&held))?
        }
        _ => None,
    }
}

/// Whether the sequence is a `List` that reads its elements late
/// (`List.from-iterator`, `(gather …).List`).
// Cost: O(1).
fn is_late_list(body: &SeqBody) -> bool {
    matches!(body.view(), SeqView::List | SeqView::ItemList)
}

/// [`seq_as_list`] for a `List` that reads its elements late.
// Cost: O(1) for another value, O(n) for such a list, n = its elements.
fn late_list_as_list(value: &Value) -> Option<Value> {
    let late = |held: &Value| matches!(held.descalarize().view(), ValueView::Seq(body) if is_late_list(&body));
    value.with_deref(late).then(|| seq_as_list(value)).flatten()
}

/// `err`, raised by a store into the `List` standing for the Slip, as the
/// Slip's own refusal. An error about another list is returned as it is.
// Cost: O(g), g = length of the list's gist.
pub(crate) fn name_slip_refusal(mut err: RuntimeError, list: &Value) -> RuntimeError {
    if err.message == "Can not remove elements from a List" {
        return RuntimeError::new("Can not remove elements from a Slip");
    }
    if err.message == "Type List does not support associative indexing." {
        return RuntimeError::new("Type Slip does not support associative indexing.");
    }
    if !err.message.starts_with("Cannot modify an immutable List (") {
        return err;
    }
    let gist = crate::runtime::utils::gist_value(list);
    let of_list = RuntimeError::assignment_ro_typename("List", &gist);
    if err.message != of_list.message {
        return err;
    }
    let of_slip = RuntimeError::assignment_ro_typename("Slip", &gist);
    match err.take_refused_element() {
        Some(held) => of_slip.refusing(held),
        None => of_slip,
    }
}

/// Store `val` into element `key` of the Slip `target`: `None` when `target`
/// is no Slip.
// Cost: O(n), n = the Slip's elements.
pub(crate) fn store_into_slip(
    target: &Value,
    key: &str,
    val: &Value,
) -> Option<Result<(), RuntimeError>> {
    let mut list = slip_as_list(target)?;
    let stored = crate::vm::vm_var_assign_index_named::assign_into_nested_container(
        &mut list,
        key,
        val.clone(),
    );
    Some(stored.map_err(|err| name_slip_refusal(err, &list)))
}

/// The positions the slice subscript `index` names in a list of `len`
/// elements, nested lists flattened; `None` for a subscript that names no
/// position by a plain integer. An endless range stops at the list's end.
// Cost: O(k), k = positions.
fn slice_positions(index: &Value, len: usize, out: &mut Vec<i64>) -> Option<()> {
    if let Some(indices) = crate::runtime::utils::expand_unbounded_range_dim(index, len) {
        return indices
            .iter()
            .try_for_each(|item| slice_positions(item, len, out));
    }
    if index.is_range() {
        let indices = crate::vm::vm_var_assign_typed::slice_indices_from_index(index)?;
        out.extend(indices.into_iter().map(|i| i as i64));
        return Some(());
    }
    if let Some(items) = index.descalarize().as_list_items() {
        return items
            .iter()
            .try_for_each(|item| slice_positions(item, len, out));
    }
    let position = crate::vm::vm_var_multidim_helpers::index_to_usize(&index.deref_container())?;
    out.push(i64::try_from(position).ok()?);
    Some(())
}

impl Interpreter {
    /// `list[index] = val` for an immutable list (a List or a Seq) and a slice
    /// or a `*-1` for `index`: each value goes into the container of its element, in order, an
    /// element without a value left gets `Nil`, and the first element without a
    /// container refuses the store. Answers the elements, or `None` for any
    /// other target or subscript, which is left to the caller.
    // Cost: O(k + v), k = positions, v = values of `val`.
    pub(crate) fn store_list_slice(
        &mut self,
        list: &Value,
        index: &Value,
        val: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        let list = list.descalarize();
        let is_list = match list.view() {
            ValueView::Array(_, kind) => kind.is_immutable_list(),
            ValueView::Seq(_) => true,
            _ => false,
        };
        // `*-1` names a position only once the length is known, `lazy 0..5`
        // stops at the list's end.
        let from_end = matches!(index.view(), ValueView::Sub(_));
        let lazy = matches!(index.view(), ValueView::LazyList(_));
        let is_slice = lazy
            || matches!(index.view(), ValueView::Whatever)
            || crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(index);
        if !is_list {
            return Ok(None);
        }
        if !(is_slice || from_end) {
            // An element of a `Buf` is stored through the reference to it.
            let Some(element) = crate::vm::vm_element_reference::listed_reference(list, index)
            else {
                return Ok(None);
            };
            return self
                .assign_lvalue_container(&element, val.clone())
                .transpose();
        }
        let elements = match list.view() {
            ValueView::Seq(body) => {
                let body = std::sync::Arc::clone(&body);
                body.mark_cache_requested();
                self.reify_seq_body(&body)?
            }
            _ => list.as_list_items().unwrap_or_default().to_vec(),
        };
        let as_list = Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(elements)),
            ArrayKind::List,
        );
        let elements = as_list.as_list_items().unwrap_or_default();
        let index = if lazy {
            let read = self.assignment_rhs_values_bounded(index, elements.len())?;
            let within = |i: &Value| {
                crate::vm::vm_var_multidim_helpers::index_to_usize(i)
                    .is_some_and(|i| i < elements.len())
            };
            Value::array(read.into_iter().take_while(within).collect())
        } else {
            self.resolve_whatever_index_for_target(index.clone(), Some(&as_list))
        };
        if from_end && !crate::vm::vm_hyper_method_ops::hyper_subscript_index_is_slice(&index) {
            let element = crate::vm::vm_var_multidim_helpers::index_to_usize(&index)
                .and_then(|i| elements.get(i));
            return match element {
                Some(element) => match self.assign_lvalue_container(element, val.clone()) {
                    Some(stored) => Ok(Some(stored?)),
                    None => Err(self.refuse_list_store(list, &index)),
                },
                None => Ok(None),
            };
        }
        let mut positions = Vec::new();
        if slice_positions(&index, elements.len(), &mut positions).is_none() {
            return Ok(None);
        }
        let values: Vec<Value> = self
            .assignment_rhs_values_bounded(val, positions.len())?
            .into_iter()
            .map(Value::into_deref)
            .collect();
        let mut values = values.into_iter();
        let mut stored = Vec::with_capacity(positions.len());
        for position in positions {
            let element = usize::try_from(position)
                .ok()
                .and_then(|i| elements.get(i))
                .cloned()
                .unwrap_or(Value::NIL);
            let value = values.next().unwrap_or(Value::NIL);
            match self.assign_lvalue_container(&element, value) {
                Some(result) => result?,
                None => return Err(Self::refuse_element_store(element.into_deref())),
            };
            stored.push(element);
        }
        Ok(Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(stored)),
            ArrayKind::List,
        )))
    }

    /// Replace a Slip target `depth` entries below the top of the stack by
    /// the `List` of its elements, and answer that `List`.
    // Cost: O(1) for another target, O(n) for a Slip, n = its elements.
    pub(crate) fn slip_target_as_list(&mut self, depth: usize) -> Option<Value> {
        let at = self.stack.len().checked_sub(depth + 1)?;
        let list = slip_as_list(&self.stack[at])?;
        self.stack[at] = list.clone();
        Some(list)
    }

    /// `$s[index] = val` for a variable holding a Seq and an index
    /// [`Self::store_list_slice`] takes, with `val` and the index on the stack.
    /// `false`, the stack untouched, for any other store.
    // Cost: O(1) for a variable holding no Seq, else `store_list_slice`.
    pub(crate) fn try_named_seq_slice_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) -> Result<bool, RuntimeError> {
        let root = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self.env().get_sym(code.const_sym(name_idx)),
        };
        let seq = match root.map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => cell.load(),
            Some(_) => root.cloned().unwrap_or(Value::NIL),
            None => return Ok(false),
        };
        if !matches!(seq.descalarize().view(), ValueView::Seq(_)) {
            return Ok(false);
        }
        let [.., val, index] = self.stack.as_slice() else {
            return Ok(false);
        };
        let (val, index) = (val.clone(), index.clone());
        let Some(stored) = self.store_list_slice(&seq, &index, &val)? else {
            return Ok(false);
        };
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(stored);
        Ok(true)
    }

    /// `$l[1]++` where the list in the variable holds a reference to an element
    /// of a `Buf`: the step on that element, taking the index off the stack.
    /// `false` when it holds none there.
    // Cost: O(1).
    pub(crate) fn step_listed_reference(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        increment: bool,
        return_new: bool,
    ) -> Result<bool, RuntimeError> {
        let root = match slot {
            Some(slot) => self.locals.get(slot as usize),
            None => self.env().get_sym(code.const_sym(name_idx)),
        };
        let Some((root, index)) = root.zip(self.stack.last()) else {
            return Ok(false);
        };
        let held = root.deref_container();
        let list = held.descalarize();
        // `@a.lazy[0]++`: the lazy list hands on the element's container.
        if matches!(list.view(), ValueView::LazyList(_)) {
            let index = index.clone();
            let Some(element) = self.lazy_list_element_cell(list, &index)? else {
                let Some(position) = crate::vm::vm_var_multidim_helpers::index_to_usize(&index)
                else {
                    return Ok(false);
                };
                let held = self.pull_source_element(list, position)?;
                let op = crate::opcode::compound_store_sites::CompoundStore::step(
                    !return_new,
                    increment,
                )
                .step_routine()
                .unwrap_or_default();
                return Err(
                    crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(
                        op,
                        Some(&held.unwrap_or(Value::NIL)),
                    ),
                );
            };
            return self.step_listed_cell(&element, increment, return_new);
        }
        let Some(element) = crate::vm::vm_element_reference::listed_reference(list, index) else {
            return Ok(false);
        };
        self.stack.pop();
        let old = self.auto_fetch_proxy(&element)?;
        let new = if increment {
            self.increment_value_smart(&old)?
        } else {
            self.decrement_value_smart(&old)?
        };
        self.assign_proxy_lvalue(element, new.clone())?;
        self.stack.push(if return_new { new } else { old });
        Ok(true)
    }

    /// Step the element container `element`, taking the index off the stack.
    // Cost: O(1).
    fn step_listed_cell(
        &mut self,
        element: &Value,
        increment: bool,
        return_new: bool,
    ) -> Result<bool, RuntimeError> {
        self.stack.pop();
        let fetched = self.auto_fetch_proxy(&element.deref_container())?;
        let old = Self::normalize_incdec_source(fetched);
        let new = if increment {
            self.increment_value_smart(&old)?
        } else {
            self.decrement_value_smart(&old)?
        };
        if let Some(stored) = self.assign_lvalue_container(element, new.clone()) {
            stored?;
        }
        self.stack.push(if return_new { new } else { old });
        Ok(true)
    }

    /// [`Self::with_slip_root_as_list`] for a step (`$s[0]++`), which takes the
    /// elements of a Seq the same way.
    // Cost: `op`'s, plus O(n) for a Slip or a Seq of n elements.
    pub(crate) fn with_listed_root<R>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        op: impl FnOnce(&mut Self) -> Result<R, RuntimeError>,
    ) -> Result<R, RuntimeError> {
        self.pull_sequence_root(code, name_idx, slot, |_| true)?;
        self.with_root_as_list(
            code,
            name_idx,
            slot,
            |root| slip_as_list(root).or_else(|| seq_as_list(root)),
            op,
        )
    }

    /// Run `op`, an element store or `:delete` on the variable at `name_idx` /
    /// `slot`, with a Slip held by the variable replaced by the `List` of its
    /// elements for as long as `op` runs.
    // Cost: `op`'s, plus O(n) for a Slip of n elements.
    pub(crate) fn with_slip_root_as_list<R>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        op: impl FnOnce(&mut Self) -> Result<R, RuntimeError>,
    ) -> Result<R, RuntimeError> {
        self.pull_sequence_root(code, name_idx, slot, is_late_list)?;
        self.with_root_as_list(
            code,
            name_idx,
            slot,
            |root| slip_as_list(root).or_else(|| late_list_as_list(root)),
            op,
        )
    }

    /// Read the sequence the variable holds to its end, when `wanted` accepts
    /// it. An endless one is left as it is.
    // Cost: O(1) for another value, else the pulls the sequence still has to do.
    fn pull_sequence_root(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        wanted: impl Fn(&SeqBody) -> bool,
    ) -> Result<(), RuntimeError> {
        let held_body = |root: &Value| {
            root.with_deref(|held| match held.descalarize().view() {
                ValueView::Seq(body) if wanted(&body) && !body.is_lazy() => {
                    Some(std::sync::Arc::clone(&body))
                }
                _ => None,
            })
        };
        let name = code.const_sym(name_idx);
        let body = match slot {
            Some(slot) => self.locals.get(slot as usize).and_then(held_body),
            None => match self.unit_lexical_slot(name.as_str(), Some(name)) {
                Some(root) => held_body(&root),
                None => self.env().get_sym(name).and_then(held_body),
            },
        };
        if let Some(body) = body {
            self.pull_seq_body(&body)?;
        }
        Ok(())
    }

    /// Run `op`, which stores into an element of the variable, with a `Proxy`
    /// the variable holds replaced by what it FETCHes.
    // Cost: `op`'s, plus one FETCH for a `Proxy`.
    pub(crate) fn with_proxy_root<R>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        op: impl FnOnce(&mut Self) -> Result<R, RuntimeError>,
    ) -> Result<R, RuntimeError> {
        self.with_root_as_list(code, name_idx, slot, |_| None, op)
    }

    /// Run `op` with the value of the variable replaced by the list `listed`
    /// makes of it, and a `Proxy` by what it FETCHes.
    // Cost: `op`'s and `listed`'s, plus one FETCH for a `Proxy`.
    fn with_root_as_list<R>(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        listed: impl Fn(&Value) -> Option<Value>,
        op: impl FnOnce(&mut Self) -> Result<R, RuntimeError>,
    ) -> Result<R, RuntimeError> {
        let slot = slot.map(|slot| slot as usize);
        let name = code.const_sym(name_idx);
        // A program-level `my` seen from a routine lives in the unit's table.
        let unit = match slot {
            Some(_) => None,
            None => self.unit_lexical_slot(name.as_str(), Some(name)),
        };
        let root = match slot {
            Some(slot) => self.locals.get(slot),
            None => unit.as_ref().or_else(|| self.env().get_sym(name)),
        };
        // A `Proxy` stands for what it FETCHes: the element belongs to that.
        let proxy = root
            .filter(|root| root.with_deref(Value::is_proxy_value))
            .map(Value::deref_container);
        let fetched = match &proxy {
            Some(proxy) => Some(self.auto_fetch_proxy(proxy)?),
            None => None,
        };
        let listed = |held: &Value| match &fetched {
            Some(fetched) if held.with_deref(Value::is_proxy_value) => {
                Some(listed(fetched).unwrap_or_else(|| fetched.clone()))
            }
            _ => listed(held),
        };
        let root = match slot {
            Some(slot) => self.locals.get(slot),
            None => unit.as_ref().or_else(|| self.env().get_sym(name)),
        };
        let Some(list) = root.and_then(&listed) else {
            return op(self);
        };
        // A `List` that reads its elements late is refused as the List it is.
        let named_list = matches!(root.map(Value::deref_container), Some(held)
            if late_list_as_list(&held).is_some());
        let held_local = slot.map(|slot| std::mem::replace(&mut self.locals[slot], list.clone()));
        if unit.is_some() {
            self.unit_lexical_slot_replace(name.as_str(), Some(name), list.clone());
        }
        let held_env = self
            .env()
            .get_sym(name)
            .filter(|value| listed(value).is_some())
            .cloned();
        if held_env.is_some() {
            self.env_mut().insert_sym(name, list.clone());
        }
        // `my $l := $p` records that `$l` names `$p`. The store must not follow
        // the record: `$p` still holds the `Proxy`, which it would replace.
        let alias_key = crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(name);
        let alias = proxy
            .is_some()
            .then(|| self.env().get_sym(alias_key).cloned())
            .flatten();
        if alias.is_some() {
            self.env_mut().insert_sym(alias_key, Value::NIL);
        }
        let result = op(self);
        if let Some(alias) = alias {
            self.env_mut().insert_sym(alias_key, alias);
        }
        if let (Some(slot), Some(held)) = (slot, held_local) {
            self.locals[slot] = held;
        }
        if let Some(held) = unit {
            self.unit_lexical_slot_replace(name.as_str(), Some(name), held);
        }
        if let Some(held) = held_env {
            self.env_mut().insert_sym(name, held);
        }
        match named_list {
            true => result,
            false => result.map_err(|err| name_slip_refusal(err, &list)),
        }
    }
}
