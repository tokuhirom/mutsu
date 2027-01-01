//! The containers a subscript of a `Buf` or a mutable QuantHash names (#23213).
//!
//! Neither keeps its elements in cells: a `Buf` element is a few bytes, a
//! `BagHash` weight an entry a zero store removes. Where the program wants the
//! element's container (a `:=`, a topic, an `is rw` argument, a list item),
//! rakudo hands out a `UIntPosRef` or a `Proxy`, and so do the producers here:
//! [`crate::runtime::native_pos_ref`] and
//! [`crate::runtime::quanthash_elem_ref`]. A plain read keeps the value.

use super::*;
use crate::builtins::method_table::positional::assigned_position;
use crate::runtime::native_pos_ref::{NativeRefKind, native_pos_ref};
use crate::runtime::quanthash_elem_ref::{is_mutable_quanthash, quanthash_elem_ref};
use crate::vm::vm_var_multidim_helpers::index_to_usize;

/// The methods whose receiver the compiler replaces by its elements' containers
/// (`HeldCells::ListedSeq`).
const LISTING_METHODS: [&str; 9] = [
    "Slip", "list", "List", "Seq", "values", "cache", "eager", "flat", "iterator",
];

impl Interpreter {
    /// The container `target[index]` (`target{index}` unless `is_positional`)
    /// names, or the `List` of those a slice selects. `None` for a receiver
    /// that is no `Buf` or mutable QuantHash, and for a subscript that names no
    /// element (a negative position, a Junction), which the plain read answers.
    // Cost: O(1) for one element, O(k) for a slice, k = its elements.
    pub(crate) fn element_reference(
        &mut self,
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        let held;
        let target = if target.is_container_ref() {
            held = target.deref_container();
            held.descalarize()
        } else {
            target.descalarize()
        };
        // An argument of a Capture that brought its container.
        if let Some(argument) = Self::captured_element_reference(target, index, is_positional) {
            return argument.is_container_ref().then_some(argument);
        }
        if is_positional {
            listed_reference(target, index).or_else(|| self.buf_element_reference(target, index))
        } else {
            quanthash_element_reference(target, index)
        }
    }

    /// Whether `target` is a Buf, whose elements can be stored to.
    // Cost: O(1).
    pub(super) fn is_mutable_buf(target: &Value) -> bool {
        target.with_deref(|held| {
            matches!(held.descalarize().view(), ValueView::Instance { class_name, .. }
                if crate::value::buf_class_names::is_buf_like_class(class_name.as_str()))
        })
    }

    /// The elements a slice of a container that does not exist yet names
    /// (`$s<a b>`, `%h<x>[0, 1]` while `$s` / `%h<x>` holds `Any`): one deferred
    /// element per key, which its first write creates, the container included.
    /// `None` when `target` is no such container, and for a subscript that
    /// lists no keys of its own (`*`, a `WhateverCode`, an endless range).
    // Cost: O(k * p), k = selected elements, p = length of the target's path.
    pub(crate) fn deferred_slice(
        target: &Value,
        index: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        let (root, path) = match target.view() {
            ValueView::ContainerRef(cell) if cell.load().is_yet_to_fill() => {
                (crate::value::EntryRoot::Cell(cell.clone()), Vec::new())
            }
            ValueView::HashEntryRef { root, path, .. }
                if crate::value::is_container_hole(&target.hash_entry_read()) =>
            {
                (root.clone(), path.clone())
            }
            _ => return None,
        };
        let keys = match index.view() {
            ValueView::Array(keys, kind) if !kind.is_itemized() => keys.to_vec(),
            ValueView::Range(..)
            | ValueView::RangeExcl(..)
            | ValueView::RangeExclStart(..)
            | ValueView::RangeExclBoth(..)
            | ValueView::GenericRange { .. }
                if !crate::value::flat::is_infinite_range(index) =>
            {
                crate::runtime::utils::value_to_list(index)
            }
            _ => return None,
        };
        let elements = keys
            .iter()
            .map(|key| {
                let key = key.deref_container();
                let one_element = match key.view() {
                    ValueView::Int(_) => !is_positional || index_to_usize(&key).is_some(),
                    ValueView::Str(_) => !is_positional,
                    _ => false,
                };
                one_element.then(|| {
                    let mut path = path.clone();
                    path.push(crate::vm::vm_var_deferred_token::deferred_path_step(
                        &key,
                        is_positional,
                    ));
                    Value::hash_entry_ref(root.clone(), path)
                })
            })
            .collect::<Option<Vec<Value>>>()?;
        Some(Value::array(elements).with_bound_slice_flag())
    }

    /// The container `$bag.AT-KEY(k)` / `$buf.AT-POS(i)` answers where the
    /// program asked the call for one (`my $x := $bag.AT-KEY("a")`).
    // Cost: O(1).
    pub(crate) fn element_reference_call(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Option<Value> {
        let is_positional = match method {
            "AT-POS" => true,
            "AT-KEY" => false,
            _ => return None,
        };
        let [index] = args else {
            return None;
        };
        self.element_reference(target, index, is_positional)
    }

    /// The container `@a.AT-POS(i)`, `@a.ASSIGN-POS(i, v)` and their `KEY` twins
    /// answer where
    /// the program asked the call for one (`my $r := @a.ASSIGN-POS(0, 6)`): the
    /// element's own, once the store ran. `None`, with nothing stored, for a
    /// receiver that is no Array or Hash.
    // Cost: as the store, and O(1) for the container.
    pub(crate) fn element_container_call(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let (is_positional, stores) = method.with_str(|name| match name {
            "ASSIGN-POS" => Some((true, true)),
            "ASSIGN-KEY" => Some((false, true)),
            "AT-POS" => Some((true, false)),
            "AT-KEY" => Some((false, false)),
            _ => None,
        })?;
        if args.len() != 1 + usize::from(stores) {
            return None;
        }
        let index = &args[0];
        // Any other subscript of a read is left to the method, which words the
        // refusal of what is no index.
        let names_one = match index.deref_container().view() {
            ValueView::Int(position) => !is_positional || position >= 0,
            ValueView::Str(_) => !is_positional,
            _ => false,
        };
        if !stores && !names_one {
            return None;
        }
        // `$p.AT-POS(0)` of a `Proxy` asks what that holds.
        let fetched = if target.with_deref(Value::is_proxy_value) {
            match self.auto_fetch_proxy(&target.deref_container()) {
                Ok(held) => Some(held),
                Err(err) => return Some(Err(err)),
            }
        } else {
            None
        };
        let target = fetched.as_ref().unwrap_or(target);
        let mut holder = target.deref_container().descalarize().clone();
        let holds_elements = match holder.view() {
            // `ASSIGN-POS` of a shaped or a native array answers the value.
            ValueView::Array(items, _) => {
                is_positional
                    && !holder.is_lazy_match_value()
                    && (!stores
                        || !crate::value::shaped_array::is_shaped_array(&holder)
                            && !items.value_type.as_deref().is_some_and(
                                crate::runtime::native_types::is_native_array_element_type,
                            ))
            }
            ValueView::Hash(..) => !is_positional,
            _ => false,
        };
        if !holds_elements {
            // An object of a class that is an Array or a Hash.
            holder = self.storage_behind_subscript(target, is_positional, method.as_str())?;
        } else if self.native_lever_a_user_override_sym(&holder, method) {
            return None;
        }
        if stores {
            let mut place = crate::builtins::method_table::ReceiverPlace::detached(&mut holder);
            let stored = crate::builtins::method_table::invoke_mut(self, &mut place, method, args)?;
            if let Err(error) = stored {
                return Some(Err(error));
            }
        }
        Some(self.container_at(holder, index, is_positional))
    }

    /// The container of the element at `index` of `holder`, an Array or a Hash.
    // Cost: O(1).
    fn container_at(
        &mut self,
        holder: Value,
        index: &Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let index = index.deref_container();
        let index = match is_positional.then(|| assigned_position(&index)).flatten() {
            Some(position) => Value::int(position as i64),
            None => index,
        };
        self.stack.push(holder);
        self.stack.push(index);
        self.exec_index_autovivify_lazy_op_raw_list_elem(true, is_positional, true)?;
        Ok(self.stack.pop().unwrap_or(Value::NIL))
    }

    /// The same for a call that gave `receiver`, a variable or an element with
    /// no value, its Array or Hash, and answered `stored`.
    // Cost: O(1).
    pub(super) fn vivified_element(
        &mut self,
        receiver: &Value,
        method: &str,
        args: &[Value],
        stored: Value,
    ) -> Result<Value, RuntimeError> {
        let is_positional = method == "ASSIGN-POS";
        let [index, _] = args else {
            return Ok(stored);
        };
        let holder = receiver.deref_container().hash_entry_read();
        let holder = holder.deref_container().descalarize().clone();
        match holder.view() {
            ValueView::Array(..) if is_positional => {}
            ValueView::Hash(..) if method == "ASSIGN-KEY" => {}
            _ => return Ok(stored),
        }
        self.container_at(holder, index, is_positional)
    }

    /// Replace an unshaped Array and the plain `Int` position of one of its
    /// elements on top of the stack by the element's container; `false` with
    /// nothing changed for any other target and index.
    // Cost: O(1).
    pub(super) fn take_array_element_cell(&mut self) -> bool {
        let [.., target, index] = self.stack.as_slice() else {
            return false;
        };
        let ValueView::Int(position) = index.view() else {
            return false;
        };
        let ValueView::Array(items, kind) = target.view() else {
            return false;
        };
        let Ok(position) = usize::try_from(position) else {
            return false;
        };
        // A lazy array is read as far as it has got: a position in it is there.
        // Another thread may be moving the items, which the general path locks.
        if kind.is_immutable_list()
            || crate::value::container_lock::multi_mutator_threads_live()
            || items
                .get(position)
                .is_none_or(crate::runtime::native_pos_ref::is_native_pos_ref)
            || crate::value::shaped_array::is_shaped_array(target)
        {
            return false;
        }
        let Some(cell) = target.array_slot_ref(position, true) else {
            return false;
        };
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(Self::bound_aggregate_or_cell(cell));
        true
    }

    /// [`Self::element_reference`] of the target and the index on top of the
    /// stack, which it takes when it answers one.
    // Cost: as `element_reference`.
    pub(crate) fn take_element_reference(&mut self, is_positional: bool) -> Option<Value> {
        let [.., target, index] = self.stack.as_slice() else {
            return None;
        };
        let (target, index) = (target.clone(), index.clone());
        let reference = self.element_reference(&target, &index, is_positional)?;
        self.stack.truncate(self.stack.len() - 2);
        Some(reference)
    }

    /// [`OpCode::ListOfVariable`]: the receiver of `$x.list`.
    // Cost: O(1) with the compiler's slot hint; O(L) by-name locals fallback,
    // L = locals of the frame.
    pub(super) fn exec_list_of_variable_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: u32,
    ) -> Result<(), RuntimeError> {
        let plain = self.stack.last().is_some_and(|value| {
            matches!(
                value.view(),
                ValueView::Int(_)
                    | ValueView::BigInt(_)
                    | ValueView::Num(_)
                    | ValueView::Rat(..)
                    | ValueView::Str(_)
                    | ValueView::Bool(_)
            )
        });
        if !plain {
            return Ok(());
        }
        self.exec_wrap_var_ref_op_fetching(
            code,
            (name_idx, slot, crate::opcode::NOT_A_LOCAL),
            false,
            false,
            false,
        )?;
        self.exec_capture_var_cell_op(code);
        let item = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.push(Value::array(vec![item]));
        Ok(())
    }

    /// `OpCode::HeldCells`: the value on top of the stack read for the
    /// containers of its elements.
    // Cost: O(1); O(n) for a Buf of n elements, for the Pairs of a Hash of n,
    // and for an Array of n wanted as a List.
    pub(crate) fn exec_held_cells_op(
        &mut self,
        cells: crate::opcode::HeldCells,
    ) -> Result<(), RuntimeError> {
        use crate::opcode::HeldCells;
        self.fetch_proxied_aggregate(0)?;
        let held = self.stack.pop().unwrap_or(Value::NIL);
        if matches!(cells, HeldCells::ListedSeq | HeldCells::ListedList) {
            // A role mixed into the array answers the method that follows.
            if let Some(view) = Self::aggregate_current_view(&held)
                && LISTING_METHODS
                    .iter()
                    .any(|method| self.types.mixin_composes_method(&view, method))
            {
                self.stack.push(held);
                return Ok(());
            }
            let read = self.builtin_array_cells(held, cells == HeldCells::ListedList)?;
            self.stack.push(read);
            return Ok(());
        }
        let bare = held.deref_container();
        let bare = bare.descalarize();
        let read = match bare.view() {
            _ if cells == HeldCells::Pairs => container_pairs(bare),
            ValueView::Instance { .. }
                if !matches!(cells, HeldCells::ArraySeq | HeldCells::ArrayList) =>
            {
                self.buf_element_reference(bare, &Value::WHATEVER)
            }
            ValueView::Array(_, kind) if cells != HeldCells::Buf && kind.is_real_array() => {
                Some(self.builtin_array_cells(
                    bare.clone(),
                    matches!(cells, HeldCells::List | HeldCells::ArrayList),
                )?)
            }
            _ => None,
        };
        self.stack.push(read.unwrap_or(held));
        Ok(())
    }

    /// `OpCode::HasOwnMethod`: whether the program declares the method for the
    /// value on top of the stack, which stays there.
    // Cost: O(1) amortized for a list; O(r + m) for an object, r = roles, m = MRO depth.
    pub(crate) fn exec_has_own_method_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let name = code.const_sym(name_idx);
        let target = self.stack.last().cloned().unwrap_or(Value::NIL);
        let target = target.deref_container();
        let own = match target.view() {
            ValueView::Instance { .. } | ValueView::Package(_) | ValueView::Mixin(..) => {
                self.user_method_in_reach(&target, name)
            }
            // A list, unless the program augments its class.
            _ => self.has_user_method_sym(crate::runtime::utils::value_type_name(&target), name),
        };
        self.stack.push(Value::truth(own));
    }

    /// Replace each element reference among the `n` values on top of the stack
    /// by the value it reads: the items of a list literal.
    // Cost: O(n).
    pub(crate) fn fetch_element_refs_on_top(&mut self, n: u32) {
        let start = self.stack.len().saturating_sub(n as usize);
        for item in &mut self.stack[start..] {
            if let Some(value) = fetch_element_ref(item.unwrap_varref()) {
                *item = value;
            }
        }
    }

    // Cost: O(1) for one element, O(k) for a slice, k = its elements.
    fn buf_element_reference(&mut self, target: &Value, index: &Value) -> Option<Value> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        let class = class_name.as_str();
        if !crate::value::buf_class_names::is_buf_like_class(class)
            || !crate::value::value_buf::has_buf_elems(&attributes)
            || self.has_user_method(class, "AT-POS")
        {
            return None;
        }
        let kind = NativeRefKind::of_buf_class(class);
        let len = crate::value::value_buf::buf_len_or_zero(&attributes);
        let reference = |i: usize| native_pos_ref(target.clone(), i as i64, kind);
        if matches!(index.view(), ValueView::Whatever) {
            return Some(Value::array((0..len).map(reference).collect()));
        }
        let index = self
            .resolve_generic_range_for_assign(index, len)
            .unwrap_or_else(|| index.clone());
        let index = self.resolve_whatever_index_for_target(index, Some(target));
        if let Some(i) = index_to_usize(&index) {
            return Some(reference(i));
        }
        let positions = match index.view() {
            ValueView::Array(items, kind) if !kind.is_itemized() => items
                .iter()
                .map(index_to_usize)
                .collect::<Option<Vec<usize>>>()?,
            // A range selects the elements there are.
            _ => {
                let mut positions =
                    crate::vm::vm_var_assign_typed::slice_indices_from_index(&index)?;
                positions.retain(|i| *i < len);
                positions
            }
        };
        Some(Value::array(positions.into_iter().map(reference).collect()))
    }
}

/// The Pairs of the Hash `held`, which share the containers of its values.
/// `None` for a Map, whose values have none, and for any other value.
// Cost: O(n), n = entries.
fn container_pairs(held: &Value) -> Option<Value> {
    let ValueView::Hash(data) = held.view() else {
        return None;
    };
    let is_plain = data
        .declared_type
        .as_deref()
        .is_none_or(|declared| declared == "Hash" || declared.starts_with("Hash["));
    if data.bare_values || !is_plain {
        return None;
    }
    crate::builtins::method_table::hash_element_pairs(held).map(Value::array)
}

/// The item of the list `target` at `index`, when it is itself a reference to
/// an element of a buffer (`$buf.list[0]`).
// Cost: O(1).
pub(crate) fn listed_reference(target: &Value, index: &Value) -> Option<Value> {
    let position = index_to_usize(index);
    // Another thread may be changing the array.
    let _read_exclusion = crate::value::container_lock::multi_mutator_threads_live()
        .then(|| crate::value::container_lock::ContainerStructGuard::acquire_for(None, target));
    let item = match target.view() {
        ValueView::Array(items, _) => {
            // Another thread may be moving the items of a shared Array.
            let _read =
                crate::value::container_lock::ContainerStructGuard::acquire_for(None, target);
            items.get(position?).cloned()
        }
        ValueView::Seq(items) => items.get(position?).cloned(),
        _ => None,
    }?;
    crate::runtime::native_pos_ref::is_native_pos_ref(&item).then_some(item)
}

/// `list` with the references to buffer elements in it read.
// Cost: O(n), n = the list's items.
pub(crate) fn list_as_read(list: &Value) -> Value {
    let list = &crate::value::container_read::read_operand(list.clone());
    match list.view() {
        ValueView::Array(items, kind)
            if items
                .iter()
                .any(crate::runtime::native_pos_ref::is_native_pos_ref) =>
        {
            let items = items
                .iter()
                .map(|item| fetch_element_ref(item).unwrap_or_else(|| item.clone()))
                .collect();
            Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(items)),
                kind,
            )
        }
        _ => list.clone(),
    }
}

/// The value an element reference reads; `None` for anything else, a user's
/// `Proxy` included.
// Cost: O(1), O(1) expected for a weight.
pub(crate) fn fetch_element_ref(value: &Value) -> Option<Value> {
    if !value.is_proxy_value() {
        return None;
    }
    crate::runtime::native_pos_ref::fetch_native_pos_ref(value)
        .or_else(|| crate::runtime::quanthash_elem_ref::fetch_quanthash_elem_ref(value))
}

// Cost: O(1) for one key, O(k) for a slice, k = its keys.
fn quanthash_element_reference(target: &Value, index: &Value) -> Option<Value> {
    if !is_mutable_quanthash(target) {
        return None;
    }
    let reference = |key: Value| quanthash_elem_ref(target.clone(), key);
    let list = |keys: Vec<Value>| Some(Value::array(keys.into_iter().map(reference).collect()));
    match index.view() {
        ValueView::Junction { .. } | ValueView::Sub(_) => None,
        ValueView::Whatever => list(match target.view() {
            ValueView::Set(set, _) => set.iter().map(|k| set.typed_key(k)).collect(),
            ValueView::Bag(bag, _) => bag.keys().map(|k| bag.typed_key(k)).collect(),
            ValueView::Mix(mix, _) => mix.keys().map(|k| mix.typed_key(k)).collect(),
            _ => return None,
        }),
        ValueView::Array(keys, kind) if !kind.is_itemized() => list(keys.to_vec()),
        ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..)
            if !crate::value::flat::is_infinite_range(index) =>
        {
            list(crate::runtime::utils::value_to_list(index))
        }
        _ if super::vm_hyper_method_ops::hyper_subscript_index_is_slice(index) => None,
        _ => Some(reference(index.deref_container())),
    }
}

/// The error of `target[i] := v` / `target{k} := v` when `target` keeps its
/// elements in no container to replace: a `Buf`, or a QuantHash; or when it is a
/// Hash and `i` a position. `None` for any other target. The user's own `BIND-POS` / `BIND-KEY` is the caller's to
/// have dispatched first.
// Cost: O(1).
pub(crate) fn element_bind_refusal(target: &Value, is_positional: bool) -> Option<RuntimeError> {
    let target = target.deref_container();
    let target = target.descalarize();
    let mut attrs = crate::value::ValueMap::default();
    if is_positional
        && matches!(
            target.view(),
            ValueView::Hash(_) | ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        )
    {
        // `Any.BIND-POS` refuses: a Hash has no positions.
    } else if is_positional {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if !crate::value::buf_class_names::is_buf_like_class(class_name.as_str())
            || !crate::value::value_buf::has_buf_elems(&attributes)
        {
            return None;
        }
    } else {
        if !matches!(
            target.view(),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
        ) {
            return None;
        }
        attrs.insert(
            "target".to_string(),
            Value::str(crate::value::what_type_name(target)),
        );
    }
    Some(RuntimeError::typed("X::Bind", attrs))
}
