//! Element saves for `let`/`temp` (`temp @a[i]`, `temp $t[1]<k>[1]`): the
//! `LetSaveElem` / `LetSaveElemVivified` opcodes (#9434).

use super::*;

impl Interpreter {
    /// `LetSaveElem` / `LetSaveElemVivified`: save the element `container[key]`
    /// to be written back into it in place at scope exit. Rakudo temporizes the element container the same way, so
    /// the rest of the container -- and anything else bound to a part of it --
    /// is left alone (#9434). `vivified` is the second half of a save whose
    /// container did not exist yet: the temporizing assignment just created
    /// the element, so it is saved as holding what a new one does.
    // Cost: O(1), plus the FETCH of a `Proxy` in the element and what a lazy array
    // has to produce up to it; one call of an object's own `AT-KEY` / `AT-POS`.
    pub(super) fn exec_let_save_elem_op(
        &mut self,
        is_temp: bool,
        is_positional: bool,
        vivified: bool,
    ) -> Result<(), RuntimeError> {
        let key = self.stack.pop().unwrap_or(Value::NIL);
        let raw_container = self.stack.pop().unwrap_or(Value::NIL);
        let mut container = raw_container.deref_container().into_descalarized();
        // `temp $p<a>` of a `$p` bound to a Proxy: an element of what it holds.
        if container.is_proxy_value() {
            container = self
                .auto_fetch_proxy(&container)?
                .deref_container()
                .into_descalarized();
        }
        // The elements of an `is Hash` / `is Array` object are its storage's.
        // The save keeps the object, not the storage: a store detaches a
        // storage that something else holds, so the restore looks it up again.
        let storage = crate::vm::vm_storage_backed_instance::backing_container(&container);
        let saved_in = container;
        let has_storage = storage.is_some();
        let container = storage.unwrap_or_else(|| saved_in.clone());
        // A slice is a list, which is no container.
        if names_slice(&key) {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        // An object with its own `AT-KEY` / `AT-POS`: the container that
        // answers is saved, and a value is refused. The method of the other
        // subscript does not answer for this one.
        let own = if is_positional { "AT-POS" } else { "AT-KEY" };
        let accessor = self
            .object_subscript_accessor(&saved_in, is_positional)
            .filter(|accessor| *accessor == own);
        if let Some(accessor) = accessor {
            let index =
                crate::vm::vm_positional_index_key::protocol_method_key(accessor, key.clone());
            let element =
                self.try_compiled_method_or_interpret(saved_in.clone(), accessor, vec![index])?;
            if element.is_container_ref()
                || element.is_proxy_value()
                || matches!(element.view(), ValueView::HashEntryRef { .. })
            {
                let held = if element.is_proxy_value() {
                    element.clone()
                } else {
                    element.deref_container()
                };
                let old = self.auto_fetch_proxy(&held)?;
                self.control
                    .let_saves_push_elem(element, Value::NIL, old, is_temp);
                if !vivified {
                    self.stack.push(Value::FALSE);
                }
                return Ok(());
            }
            // The storage of an `is Hash` / `is Array` object still has the
            // container when the method answered its value.
            if !has_storage {
                return Err(RuntimeError::localizer_no_container(if is_temp {
                    "temp"
                } else {
                    "let"
                }));
            }
        }
        // `@a[*+0]` names another element once the assignment has made one, so
        // it cannot be asked again after it.
        let by_length = matches!(key.view(), ValueView::Sub(_));
        let key = if is_positional && matches!(container.view(), ValueView::Array(..)) {
            // An element a lazy array has yet to produce exists.
            self.reify_array_for_index(&container, &key)?;
            self.resolve_whatever_index_for_target(key, Some(&container))
        } else {
            key
        };
        let captured = matches!(key.view(), ValueView::Int(_));
        let captured = Self::captured_element_reference(&container, &key, captured);
        let listed = match captured {
            None if is_positional => self.listed_item(&container, &key)?,
            captured => captured,
        };
        if let Some(item) = listed {
            // An item of a List or a Seq that is a container: what it holds is
            // saved, and stored back into it.
            if !item.is_container_ref() {
                return Err(RuntimeError::localizer_no_container(if is_temp {
                    "temp"
                } else {
                    "let"
                }));
            }
            let old = self.auto_fetch_proxy(&item.deref_container())?;
            self.control
                .let_saves_push_elem(item, Value::NIL, old, is_temp);
            if !vivified {
                self.stack.push(Value::FALSE);
            }
            return Ok(());
        }
        // `sub f(*%h) { temp %h<k> }` of a value, `%h<k> := 5`.
        if crate::vm::vm_var_index_tracking::element_has_no_container(Some(&container), &key) {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        // A `Buf` element or a QuantHash weight has no container to save; its
        // value is, and the restore stores it back (#23213).
        // (`is_positional` is not asked: `$b<a>` on a scalar arrives with it set.)
        let positional = !crate::runtime::quanthash_elem_ref::is_mutable_quanthash(&container);
        let by_value = self.element_reference(&container, &key, positional);
        let is_container = by_value.is_some()
            || matches!(container.view(), ValueView::Array(..) | ValueView::Hash(_));
        // A Set, a Bag or a Mix has no containers and never gets one.
        if !is_container
            && matches!(
                container.view(),
                ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..)
            )
        {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        if !is_container {
            // Nothing to address yet: ask the compiled code to save the element
            // again once the assignment has vivified the path. The vivified
            // pass on a still-missing container (a `temp` with no assignment)
            // has nothing to restore.
            if !vivified {
                self.stack.push(Value::TRUE);
            }
            return Ok(());
        }
        if let Some(reference) = by_value {
            self.save_referenced_elements(&reference, is_temp)?;
            if !vivified {
                self.stack.push(Value::FALSE);
            }
            return Ok(());
        }
        // An element bound to a Proxy: the store goes through it, so what it
        // fetches is saved, and stored back the same way.
        if !vivified {
            let held = element_value_for_save(&container, &key);
            if held.is_proxy_value() {
                self.save_referenced_elements(&held, is_temp)?;
                self.stack.push(Value::FALSE);
                return Ok(());
            }
        }
        // An entry of a Map is a value, unless a container was put there.
        if !vivified && is_map_value(&container, &key) {
            return Err(RuntimeError::localizer_no_container(if is_temp {
                "temp"
            } else {
                "let"
            }));
        }
        // The container of an element is what is saved, so that a store of
        // another one in its place (`@a = 5, 6`, `@a.shift`) is kept.
        if !vivified && let Some(cell) = existing_element_cell(&container, &key) {
            let old = self.auto_fetch_proxy(&cell.deref_container())?;
            self.control
                .let_saves_push_elem(cell, Value::NIL, old, is_temp);
            self.stack.push(Value::FALSE);
            return Ok(());
        }
        if !is_storable(&container) {
            // A List without that item: the assignment refuses it, and there
            // is nothing to restore.
            if !vivified {
                self.stack.push(Value::TRUE);
            }
            return Ok(());
        }
        let old = if vivified {
            let old = missing_element_value(&container);
            // The assignment made the element: its container is what is
            // restored, so that a deleted element does not come back.
            if let Some(cell) = existing_element_cell(&container, &key) {
                self.control
                    .let_saves_push_elem(cell, Value::NIL, old, is_temp);
                return Ok(());
            }
            // Still not there: a shaped array has no such element.
            if matches!(container.view(), ValueView::Array(_, kind) if kind.is_shaped())
                && !has_element(&container, &key)
            {
                return Ok(());
            }
            old
        } else if !by_length && !has_element(&container, &key) {
            // The assignment creates the element, or refuses to (a shaped
            // array): saved once it has.
            self.stack.push(Value::TRUE);
            return Ok(());
        } else {
            // A `Proxy` in the element is saved as what it reads.
            self.auto_fetch_proxy(&element_value_for_save(&container, &key))?
        };
        self.control
            .let_saves_push_elem(saved_in.clone(), key, old, is_temp);
        if !vivified {
            self.stack.push(Value::FALSE);
        }
        Ok(())
    }

    /// The item `key` of `list` when that is a List or a Seq; `None` for any
    /// other container and for an item it does not have.
    // Cost: O(1), plus reading an unread Seq up to the item.
    fn listed_item(&mut self, list: &Value, key: &Value) -> Result<Option<Value>, RuntimeError> {
        let Some(at) = crate::vm::vm_var_multidim_helpers::index_to_usize(key) else {
            return Ok(None);
        };
        match list.view() {
            ValueView::Array(items, kind)
                if !kind.is_real_array() && !kind.is_shaped() && !items.is_lazy() =>
            {
                Ok(items.items().get(at).cloned())
            }
            ValueView::Seq(_) => {
                self.reify_map_grep_seq(list)?;
                let ValueView::Seq(body) = list.view() else {
                    return Ok(None);
                };
                let body = std::sync::Arc::clone(&body);
                self.reify_seq_body_prefix(&body, at + 1)?;
                Ok(body.get(at).cloned())
            }
            _ => Ok(None),
        }
    }

    /// Save what `reference` reads (each of the references a slice lists), to
    /// be stored back through it at scope exit.
    // Cost: O(1) for one element; O(k) for a slice, k = its elements.
    pub(super) fn save_referenced_elements(
        &mut self,
        reference: &Value,
        is_temp: bool,
    ) -> Result<(), RuntimeError> {
        if let ValueView::Array(references, _) = reference.view() {
            for reference in references.iter() {
                self.save_referenced_elements(reference, is_temp)?;
            }
            return Ok(());
        }
        let old = self.auto_fetch_proxy(reference)?;
        self.control
            .let_saves_push_elem(reference.clone(), Value::NIL, old, is_temp);
        Ok(())
    }
}

/// Whether the subscript `key` names several elements.
/// An itemized list is one key.
// Cost: O(1).
fn names_slice(key: &Value) -> bool {
    match key.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Whatever => true,
        _ => key.is_range(),
    }
}

/// The Scalar of the element `container[key]`; `None` for an element that does
/// not exist and for the elements of a native or a shaped array, which have
/// none.
// Cost: O(1) expected.
fn existing_element_cell(container: &Value, key: &Value) -> Option<Value> {
    match container.view() {
        ValueView::Array(items, kind) => {
            let at = crate::vm::vm_var_multidim_helpers::index_to_usize(key)?;
            let native = items
                .value_type
                .as_deref()
                .is_some_and(|ty| crate::native_values::native_element_default(ty).is_some());
            (!native && !kind.is_shaped() && !items.is_lazy() && at < items.len())
                .then(|| container.array_slot_ref(at, true))
                .flatten()
        }
        ValueView::Hash(map) => {
            let (key, _) = Interpreter::hash_store_key(&map, key);
            map.map
                .contains_key(&key)
                .then(|| container.hash_slot_ref(&key, true))
                .flatten()
        }
        _ => None,
    }
}

/// Whether `container[key]` is an entry of a Map that holds a bare value.
/// Rakudo also has a container in the entry of `Map.new("k", $x)`, which mutsu
/// does not keep.
// Cost: O(1) expected.
fn is_map_value(container: &Value, key: &Value) -> bool {
    container.is_immutable_map()
        && matches!(container.view(), ValueView::Hash(map)
            if map
                .map
                .get(&Interpreter::hash_store_key(&map, key).0)
                .is_some_and(|held| !held.is_container_ref()))
}

/// Whether an element of `container` can be assigned to: not for a List.
// Cost: O(1).
fn is_storable(container: &Value) -> bool {
    match container.view() {
        ValueView::Array(_, kind) => kind.is_real_array() || kind.is_shaped(),
        _ => true,
    }
}

/// Whether `container` has the element `key`.
// Cost: O(1) expected.
fn has_element(container: &Value, key: &Value) -> bool {
    match container.view() {
        ValueView::Array(items, _) => crate::vm::vm_var_multidim_helpers::index_to_usize(key)
            .is_none_or(|at| at < items.len()),
        ValueView::Hash(map) => map
            .map
            .contains_key(&Interpreter::hash_store_key(&map, key).0),
        _ => true,
    }
}

/// The value the element `container[key]` holds, decontainerized (the
/// restore writes it back THROUGH the element's container), or `Any` for a
/// missing element.
fn element_value_for_save(container: &Value, key: &Value) -> Value {
    let found = match container.view() {
        ValueView::Array(items, _) => crate::vm::vm_var_multidim_helpers::index_to_usize(key)
            .and_then(|i| items.items().get(i).cloned()),
        ValueView::Hash(map) => map
            .map
            .get(&Interpreter::hash_store_key(&map, key).0)
            .cloned(),
        _ => None,
    };
    match found {
        Some(v) => v.deref_container(),
        None => missing_element_value(container),
    }
}

/// What a new element of `container` holds before anything is assigned to it:
/// the container's `is default`, else its value type.
// Cost: O(1).
fn missing_element_value(container: &Value) -> Value {
    let of = |default: Option<&Value>, value_type: Option<&str>| {
        default.cloned().or_else(|| {
            let ty = value_type?;
            crate::native_values::native_element_default(ty)
                .or_else(|| Some(Value::package(crate::symbol::Symbol::intern(ty))))
        })
    };
    match container.view() {
        ValueView::Array(items, _) => of(items.default.as_deref(), items.value_type.as_deref()),
        ValueView::Hash(map) => of(map.default.as_deref(), map.value_type.as_deref()),
        _ => None,
    }
    .unwrap_or_else(|| Value::package(crate::symbol::wk::any()))
}
