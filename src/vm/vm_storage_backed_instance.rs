//! Element stores into an `is Hash` / `is Array` subclass instance's backing
//! storage, for the nested subscript-assign paths (#12907): such an instance
//! is an existing container to descend into, never one to autovivify over.

use super::*;

/// Whether `v` is an `is Hash` / `is Array` subclass instance, whose
/// subscripts address its backing storage.
// Cost: O(1).
pub(super) fn is_storage_backed_instance(v: &Value) -> bool {
    matches!(v.view(), ValueView::Instance { attributes, .. }
        if attributes.contains_key(crate::symbol::wk::hash_storage())
            || attributes.contains_key(crate::symbol::wk::array_storage()))
}

/// Store `val` at `key` of an `is Hash` / `is Array` subclass instance's
/// backing storage, in place through its shared attribute cell: a hash
/// key for an associative subscript, an index for a positional one. A
/// `bind` installs `val` as the slot (a `:=` cell); otherwise it stores
/// through any container already there. `false` when `target` has no such
/// storage for this subscript (or a positional key is no index). A `Map`
/// subclass refuses.
// Cost: O(1) amortized (one storage insert; an index past the end extends
// the array to it, O(i)).
pub(super) fn store_into_storage_backed_instance(
    target: &Value,
    key: &str,
    positional: bool,
    val: Value,
    bind: bool,
) -> Result<bool, RuntimeError> {
    let ValueView::Instance { attributes, .. } = target.view() else {
        return Ok(false);
    };
    if positional {
        let Ok(i) = key.parse::<usize>() else {
            return Ok(false);
        };
        if !attributes.contains_key(crate::symbol::wk::array_storage()) {
            return Ok(false);
        }
        attributes.with_attr_mut("__mutsu_array_storage", |storage| {
            storage.with_array_mut(|gc, _| {
                let arr = crate::value::gc_data_mut(gc);
                while arr.len() <= i {
                    arr.push(Value::package(crate::symbol::wk::any()));
                }
                if bind {
                    arr.replace_elem_raw(i, val.clone());
                } else {
                    arr.assign_elem_through_raw(i, val.clone());
                }
            });
        });
        return Ok(true);
    }
    if !attributes.contains_key(crate::symbol::wk::hash_storage()) {
        return Ok(false);
    }
    // The storage of a `Map` subclass is immutable.
    if let Some(storage) = attributes
        .as_map()
        .get(crate::symbol::wk::hash_storage())
        .filter(|storage| storage.is_immutable_map())
    {
        let type_name = crate::value::types::what_type_name(target);
        return Err(if bind {
            RuntimeError::bind(&type_name)
        } else {
            crate::runtime::refuse_map_assignment_of(&type_name, storage, &Value::str_from(key))
        });
    }
    attributes.with_attr_mut("__mutsu_hash_storage", |storage| {
        storage.with_hash_mut(|gc| {
            let hash = &mut crate::value::gc_data_mut(gc).map;
            if bind {
                hash.insert(key.to_string(), val.clone());
            } else {
                Value::hash_insert_through(hash, key.to_string(), val.clone());
            }
        });
    });
    Ok(true)
}

/// The backing storage (a shared handle on the Hash / Array held in the
/// attribute) an intermediate `is Hash` / `is Array` instance level of a
/// nested store descends into: the hash for an associative subscript, the
/// array for a positional one. `None` for any other value.
// Cost: O(1).
pub(super) fn storage_backed_step_target(v: &Value, positional: bool) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = v.view() else {
        return None;
    };
    let key = if positional {
        "__mutsu_array_storage"
    } else {
        "__mutsu_hash_storage"
    };
    attributes.as_map().get(key).cloned()
}

/// The backing Array or Hash of an `is Array` / `is Hash` instance.
// Cost: O(1).
pub(crate) fn backing_container(v: &Value) -> Option<Value> {
    storage_backed_step_target(v, true).or_else(|| storage_backed_step_target(v, false))
}

/// [`storage_backed_step_target`] for a caller that writes through the handle
/// (binds an element, deletes one): a storage another object still shares (a
/// `.clone`) is copied into `v` first, so the write stays in `v`.
// Cost: O(1) when the storage is singly owned, O(e) for the one detaching copy.
pub(super) fn storage_backed_write_target(v: &Value, positional: bool) -> Option<Value> {
    let ValueView::Instance { attributes, .. } = v.view() else {
        return None;
    };
    let key = if positional {
        "__mutsu_array_storage"
    } else {
        "__mutsu_hash_storage"
    };
    if !attributes.contains_key(crate::symbol::Symbol::intern(key)) {
        return None;
    }
    attributes.with_attr_mut(key, |storage| {
        let detached = if positional {
            storage.with_array_mut(|gc, _| {
                gc.make_mut();
            })
        } else {
            storage.with_hash_mut(|gc| {
                gc.make_mut();
            })
        };
        detached.map(|()| storage.clone())
    })?
}

/// The refusal of a `:delete` on `target`, an `is Map` instance.
// Cost: O(1).
pub(crate) fn map_keeps_values(target: &Value) -> RuntimeError {
    RuntimeError::new(format!(
        "Can not remove values from a {}",
        crate::value::types::what_type_name(target)
    ))
}

/// The keys a slice subscript names, `None` for a subscript of one element.
/// A list of one (`$i[0,]`) is a slice; an itemized list is one element.
// Cost: O(k), k = keys.
pub(super) fn slice_keys(index: &Value) -> Option<Vec<Value>> {
    match index.view() {
        ValueView::Array(keys, kind) if !kind.is_itemized() => Some(keys.items().to_vec()),
        ValueView::Seq(keys) => Some(keys.to_vec()),
        ValueView::Slip(keys) => Some(keys.to_vec()),
        _ => None,
    }
}

/// The element type the backing array of an `is Array[T]` instance carries.
// Cost: O(1).
fn storage_element_type(attributes: &crate::value::InstanceAttrs) -> Option<String> {
    let storage = attributes
        .as_map()
        .get(crate::symbol::wk::array_storage())
        .cloned()?;
    match storage.view() {
        ValueView::Array(items, _) => items.value_type.clone(),
        _ => None,
    }
}

impl Interpreter {
    /// The Array / Hash that a `:=` or `:delete` on an element of `target`
    /// works on, when `target` is an `is Array` / `is Hash` instance whose
    /// class leaves the subscript method `protocol` (`AT-POS`, ...) alone, or
    /// an Array / Hash with roles mixed in that leave it alone.
    // Cost: O(1), see `storage_backed_write_target`; O(r) for a mixin, r = its
    // roles.
    pub(super) fn storage_behind_subscript(
        &mut self,
        target: &Value,
        positional: bool,
        protocol: &str,
    ) -> Option<Value> {
        let target = target.deref_container();
        let target = target.descalarize();
        if let ValueView::Mixin(inner, _) = target.view() {
            if self.types.mixin_composes_method(target, protocol) {
                return None;
            }
            return match inner.view() {
                ValueView::Array(..) if positional => Some(inner.as_ref().clone()),
                ValueView::Hash(_) if !positional => Some(inner.as_ref().clone()),
                _ => None,
            };
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        storage_backed_step_target(target, positional)?;
        if self.has_user_method(class_name.as_str(), protocol) {
            return None;
        }
        storage_backed_write_target(target, positional)
    }

    /// A subscript with a slice adverb (`$h<a>:p`, `$a[1]:delete:kv`) on an
    /// `is Array` / `is Hash` instance: that of its storage. `None` for another
    /// target, and where the class has subscript methods of its own that the
    /// general path has to call. `args` are those of
    /// `__mutsu_subscript_adverb`.
    // Cost: O(a), a = arguments, plus that of the subscript on the storage.
    pub(crate) fn storage_adverbs(
        &mut self,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let target = args[0].unwrap_varref().deref_container();
        let target = target.descalarize();
        if !is_storage_backed_instance(target) {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let positional = args.iter().skip(4).any(|arg| {
            matches!(arg.view(), ValueView::Str(s)
                if s.as_ref() == crate::ast::SUBSCRIPT_POSITIONAL_MARKER)
        });
        let is_delete = |arg: &Value| match arg.view() {
            ValueView::Pair(key, value) => key == "delete" && value.truthy(),
            ValueView::ValuePair(key, value) => key.to_string_value() == "delete" && value.truthy(),
            _ => false,
        };
        let deletes = args.iter().skip(4).any(is_delete);
        let (read, exists, delete) = if positional {
            ("AT-POS", "EXISTS-POS", "DELETE-POS")
        } else {
            ("AT-KEY", "EXISTS-KEY", "DELETE-KEY")
        };
        if self.has_user_method(class_name.as_str(), exists) {
            return None;
        }
        let storage = self.storage_behind_subscript(target, positional, read)?;
        if deletes && storage.is_immutable_map() {
            return Some(Err(map_keeps_values(target)));
        }
        let mut args = args.to_vec();
        args[0] = storage;
        // The storage has no name to delete through.
        if let Some(name) = args.get_mut(3) {
            *name = Value::NIL;
        }
        if !deletes || !self.has_user_method(class_name.as_str(), delete) {
            return Some(self.builtin_subscript_adverb(&args));
        }
        // The class deletes the elements itself.
        args.retain(|arg| !is_delete(arg));
        let answer = match self.builtin_subscript_adverb(&args) {
            Ok(answer) => answer,
            Err(err) => return Some(Err(err)),
        };
        let index = if positional {
            self.storage_store_index(args[1].clone(), target)
        } else {
            args[1].clone()
        };
        for key in slice_keys(&index).unwrap_or_else(|| vec![index]) {
            if let Err(err) =
                self.try_compiled_method_or_interpret(target.clone(), delete, vec![key])
            {
                return Some(Err(err));
            }
        }
        Some(Ok(answer))
    }

    /// The index of a store into `target`, resolved against the number of
    /// elements when `target` is an `is Array` instance: `*-1`, `*`, a Range.
    /// Any other target's index comes back as it is.
    // Cost: O(1), O(k) for a Range or a list of k indices.
    pub(crate) fn storage_store_index(&mut self, index: Value, target: &Value) -> Value {
        if matches!(index.view(), ValueView::Int(_)) {
            return index;
        }
        let target = target.deref_container();
        let target = target.descalarize();
        if storage_backed_step_target(target, true).is_none() {
            return index;
        }
        let index = self.resolve_whatever_index_for_target(index, Some(target));
        if index.is_range() && !crate::runtime::utils::subscript_range_end_unbounded(&index) {
            Value::array(crate::runtime::utils::value_to_list(&index))
        } else {
            index
        }
    }

    /// `$i[index] = val` on an `is Array` instance: store into the elements of
    /// its backing array, one per index of a slice (`Any` once `val` runs
    /// out). Answers the assignment's value.
    // Cost: O(1) amortized per index, as a plain Array's store.
    pub(super) fn assign_storage_elements(
        &mut self,
        attributes: &crate::value::InstanceAttrs,
        index: &Value,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        let Some(keys) = slice_keys(index) else {
            self.assign_storage_element(attributes, index, val.clone())?;
            return Ok(val);
        };
        let mut values = self.slice_source_values(&val, keys.len())?.into_iter();
        let filler = Self::native_fill_for_constraint(storage_element_type(attributes).as_deref());
        let mut assigned = Vec::with_capacity(keys.len());
        for key in &keys {
            let value = values.next().unwrap_or_else(|| filler.clone());
            self.assign_storage_element(attributes, key, value.clone())?;
            assigned.push(value);
        }
        Ok(Value::array(assigned))
    }

    // Cost: O(1) amortized; a store past the end fills the gap, O(gap).
    fn assign_storage_element(
        &mut self,
        attributes: &crate::value::InstanceAttrs,
        index: &Value,
        val: Value,
    ) -> Result<(), RuntimeError> {
        let position = crate::runtime::utils::to_int(index);
        let Ok(at) = usize::try_from(position) else {
            return Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(
                position,
            ));
        };
        let element_type = storage_element_type(attributes);
        let val = self.checked_computed_element(element_type.as_deref(), None, val)?;
        let mut refused = None;
        attributes.with_attr_mut("__mutsu_array_storage", |storage| {
            Self::with_array_storage_mut(storage, |items| {
                let old_len = items.items().len();
                if at >= old_len {
                    // ADR-0049 slice 5: skipped slots hold the standard gap
                    // marker; `initialized` is what tells them from elements.
                    let gap = Self::native_fill_for_constraint(element_type.as_deref());
                    items.resize(at + 1, gap);
                }
                // Through an element container a `for` alias or a `:=` bind
                // holds, like a plain Array's store (#10350); a `Nil` decays to
                // the element default (ADR-0049).
                if let Err(native) =
                    items.assign_elem(at, val, crate::value::ArrayKind::Array, |t| {
                        self.nominal_element_type_object(t)
                    })
                {
                    refused = Some(native);
                    return;
                }
                // The "all present" range is made before `at` is recorded, so
                // a slot skipped by the resize reads as a gap.
                items
                    .initialized
                    .get_or_insert_with(|| (0..old_len).collect())
                    .insert(at);
            });
        });
        match refused {
            Some(native) => {
                Err(native.into_error(crate::value::NativeNilStoreOp::Element(position)))
            }
            None => Ok(()),
        }
    }
}

impl Interpreter {
    /// The backing Array or Hash an element store into `target`, the value of
    /// an expression, goes to (`M[Int].new<a> = 1`): an `is Array` / `is Hash`
    /// instance whose class has no `ASSIGN-*` (`BIND-*` for a bind) of its own.
    // Cost: O(1) for any other target; else O(m), m = classes and roles of
    // the instance's type, plus `storage_backed_write_target`'s.
    pub(super) fn subclass_storage_for_store(
        &mut self,
        target: &Value,
        positional: bool,
        stored: &Value,
    ) -> Option<Value> {
        let held = target.deref_container();
        let held = held.descalarize();
        let ValueView::Instance { class_name, .. } = held.view() else {
            return None;
        };
        if !is_storage_backed_instance(held) {
            return None;
        }
        let method = match (Self::is_bind_index_value(stored), positional) {
            (false, true) => "ASSIGN-POS",
            (false, false) => "ASSIGN-KEY",
            (true, true) => "BIND-POS",
            (true, false) => "BIND-KEY",
        };
        if self.has_user_method_including_role(class_name.as_str(), method) {
            return None;
        }
        storage_backed_write_target(held, positional)
    }

    /// `%h<a>{index} = val` where `row`, the container `%h<a>`, is an
    /// `is Array` / `is Hash` instance or an object hash: the store of
    /// `$row{index} = val`, with its key object and its type checks. The assigned value is left on the
    /// stack. `false`, and nothing done, for any other container.
    // Cost: O(1) for any other container, else the element store's.
    pub(super) fn store_into_row_storage(
        &mut self,
        code: &CompiledCode,
        row: Option<Value>,
        index: &Value,
        positional: bool,
        val: &Value,
    ) -> Result<bool, RuntimeError> {
        let Some(row) = row else {
            return Ok(false);
        };
        let held = row.deref_container();
        let held = held.descalarize();
        let storage = if is_storage_backed_instance(held) {
            self.subclass_storage_for_store(held, positional, val)
        } else {
            matches!(held.view(), ValueView::Hash(map) if !positional && map.key_type.is_some())
                .then(|| held.clone())
        };
        let Some(storage) = storage else {
            return Ok(false);
        };
        // `Nil` leaves the default of the elements.
        let val = if val.is_nil() {
            self.nested_store_nil_default(Some(storage), positional)
        } else {
            val.clone()
        };
        if positional
            && !Self::is_bind_index_value(&val)
            && let ValueView::Instance { attributes, .. } = held.view()
        {
            let index = self.storage_store_index(index.clone(), &row);
            let stored = self.assign_storage_elements(&attributes, &index, val)?;
            self.stack.push(stored);
            return Ok(true);
        }
        self.stack.push(row.clone());
        self.stack.push(index.clone());
        self.stack.push(val);
        self.exec_index_assign_generic_op(code, positional)?;
        Ok(true)
    }
}

/// The element `keys` names, one subscript after the other from `root`. `None`
/// when a step of the way is missing.
// Cost: O(d), d = keys.
pub(super) fn peek_row(root: &Value, keys: &[String], positional: &[bool]) -> Option<Value> {
    let mut row = root.deref_container();
    for (key, &positional) in keys.iter().zip(positional) {
        let container = storage_backed_step_target(row.descalarize(), positional).unwrap_or(row);
        let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(root);
        row = crate::vm::vm_var_assign_bind_path::subscript_peek_step(&container, key, positional)?;
    }
    Some(row)
}
