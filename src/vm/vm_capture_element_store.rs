//! Assignment to a captured positional or named argument.
//!
//! A Capture has no element containers of its own: `$c[0] = v` is a store
//! into what was captured. A variable's cell takes it (`\($v)`), a captured
//! Array or Hash is list-assigned (`\(@h)[0] = 7, 8` is `@h = 7, 8`), and a
//! bare value or a missing element refuses.

use super::*;
use crate::value::ValueMap;

/// The element of the Capture `target` that `key` names: `None` when `target`
/// is no Capture, `Some(None)` when it has no such element.
// Cost: O(1) for a positional element; O(1) expected for a named lookup.
fn capture_element(target: &Value, key: &Value, positional_key: bool) -> Option<Option<Value>> {
    let ValueView::Capture { positional, named } = target.view() else {
        return None;
    };
    Some(if positional_key {
        usize::try_from(crate::runtime::utils::to_int(key))
            .ok()
            .and_then(|i| positional.get(i))
            .cloned()
    } else {
        named.get(&key.to_string_value()).cloned()
    })
}

/// The Array or Hash a further subscript on `$c[key]` / `$c<key>` descends
/// into, when `target` is a Capture: `Some(Err)` when the element is not one.
// Cost: as [`capture_element`].
pub(super) fn capture_subscript_aggregate(
    target: &Value,
    key: &Value,
    positional_key: bool,
    next_positional: bool,
) -> Option<Result<Value, RuntimeError>> {
    let slot = capture_element(target, key, positional_key)?.unwrap_or(Value::NIL);
    let elem = slot.deref_container();
    // `my $v; \($v)[0][1] = 8` vivifies into `$v`.
    if let ValueView::ContainerRef(cell) = slot.view()
        && !crate::runtime::types::value_is_defined(&elem)
    {
        let fresh = Interpreter::fresh_autoviv_container(next_positional);
        cell.store(fresh.clone().itemize_for_element_store());
        return Some(Ok(fresh));
    }
    let held = elem.descalarize();
    let writable = match held.view() {
        // A captured List stays; a container it holds takes the store.
        ValueView::Array(items, kind) => {
            !kind.is_immutable_list() || items.iter().any(Value::is_container_ref)
        }
        ValueView::Hash(_) => true,
        // An object answers the subscript by its own protocol, and a type
        // object vivifies: the callers' ordinary descent.
        ValueView::Instance { .. } | ValueView::Package(_) | ValueView::Mixin(..) => return None,
        _ => false,
    };
    Some(if writable {
        Ok(held.clone())
    } else {
        Err(RuntimeError::assignment_ro_value(elem))
    })
}

impl Interpreter {
    /// `$c[i] = v` / `$c<k> = v` for a `$c` holding a Capture, with the value
    /// and the index still on the stack: `None` (and nothing popped) for any
    /// other target, a slice, or an element with a store machinery of its own.
    // Cost: O(1) for a scalar element; O(e) for a captured Array or Hash, e =
    // elements stored.
    pub(super) fn try_capture_subscript_store(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        target_slot: Option<u32>,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let held = match target_slot.and_then(|slot| self.locals.get(slot as usize)) {
            Some(held) => held,
            None => self.env().get_sym(code.const_sym(name_idx))?,
        };
        let holds_capture = match held.view() {
            ValueView::Capture { .. } => true,
            ValueView::Scalar(_) | ValueView::ContainerRef(_) => matches!(
                held.deref_container().descalarize().view(),
                ValueView::Capture { .. }
            ),
            _ => false,
        };
        if !holds_capture {
            return None;
        }
        let target = held.deref_container();
        self.store_into_capture(&target, is_positional)
    }

    /// `\($x)[0] = v`: the target, the index and the value are on the stack.
    /// `None` (and the stack as it was) as [`Self::try_capture_subscript_store`].
    // Cost: as `try_capture_subscript_store`.
    pub(super) fn try_computed_capture_store(
        &mut self,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let base = self.stack.len().checked_sub(3)?;
        let target = self.stack[base].deref_container();
        if !matches!(target.descalarize().view(), ValueView::Capture { .. }) {
            return None;
        }
        // The named store's order: the value, then the index.
        self.stack[base..].rotate_left(1);
        self.stack.swap(base, base + 1);
        let target_entry = self.stack.pop()?;
        let result = self.store_into_capture(&target, is_positional);
        if result.is_none() {
            let index = self.stack.pop()?;
            let value = self.stack.pop()?;
            self.stack.extend([target_entry, index, value]);
        }
        result
    }

    /// Store `value` into the element `idx` of the Capture that `holder` holds,
    /// the last step of a longer subscript (`@a[0][0] = 7`, `$p.value[0] = 7`).
    /// `None` as [`Self::try_capture_subscript_store`].
    // Cost: O(1) when `holder` holds no Capture; as `try_capture_subscript_store`.
    pub(crate) fn store_into_captured_element(
        &mut self,
        holder: &Value,
        idx: Value,
        is_positional: bool,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        let target = holder.deref_container();
        if !matches!(target.descalarize().view(), ValueView::Capture { .. }) {
            return None;
        }
        let depth = self.stack.len();
        self.stack.extend([value.clone(), idx]);
        let stored = self.store_into_capture(&target, is_positional);
        let top = self.stack.pop();
        self.stack.truncate(depth);
        Some(stored?.map(|()| top.unwrap_or(Value::NIL)))
    }

    /// The element `idx` of the Capture that `holder` holds, as its container
    /// when it has one. `None` for any other holder or subscript.
    // Cost: O(1) expected.
    pub(super) fn captured_element_reference(
        holder: &Value,
        idx: &Value,
        is_positional: bool,
    ) -> Option<Value> {
        let target = holder.deref_container();
        if !matches!(target.descalarize().view(), ValueView::Capture { .. })
            || !matches!(idx.view(), ValueView::Int(_) | ValueView::Str(_))
        {
            return None;
        }
        capture_element(target.descalarize(), idx, is_positional)?
    }

    /// Replace an index `*-1` on top of the stack with its position in the
    /// Capture `target`, which counts its positionals.
    // Cost: O(1); O(p) for such an index, p = the Capture's positionals.
    pub(super) fn place_whatever_capture_index(&mut self, target: &Value) {
        let Some(idx) = self.stack.last() else {
            return;
        };
        if !matches!(idx.view(), ValueView::Sub(_)) {
            return;
        }
        let list = match target.deref_container().descalarize().view() {
            ValueView::Capture { positional, .. } => Value::array(positional.clone()),
            _ => return,
        };
        let idx = idx.clone();
        let position = self.resolve_whatever_index_for_target(idx, Some(&list));
        if let Some(top) = self.stack.last_mut() {
            *top = position;
        }
    }

    /// Store the value below the index on the stack into the element of the
    /// Capture `target`.
    // Cost: as `try_capture_subscript_store`.
    fn store_into_capture(
        &mut self,
        target: &Value,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let depth = self.stack.len().checked_sub(2)?;
        if is_positional {
            self.place_whatever_capture_index(target);
        }
        let idx = &self.stack[depth + 1];
        if !matches!(idx.view(), ValueView::Int(_) | ValueView::Str(_)) {
            let keys = captured_slice_keys(target, idx, is_positional)?;
            return self.store_into_captured_slice(target, keys, is_positional);
        }
        let elem = capture_element(target.descalarize(), idx, is_positional)?;
        if Self::is_bind_index_value(&self.stack[depth]) {
            return capture_bind_error(target, is_positional).map(Err);
        }
        let Some(elem) = elem else {
            return Some(Err(RuntimeError::assignment_ro_value(Value::NIL)));
        };
        if elem.is_varref() {
            return None;
        }
        // Held directly, or by the variable `$p` of `\\($p)`.
        if let Some(proxy) = super::vm_proxy_slice_store::storing_proxy(&elem) {
            self.stack.pop();
            let val = self.stack.pop().unwrap_or(Value::NIL).into_deref();
            return Some(
                loan_env!(self, store_proxy_lvalue(&proxy, val.clone()))
                    .map(|_| self.stack.push(val)),
            );
        }
        // `\(@a[5])` of a missing element: the store creates it.
        let missing = matches!(elem.view(), ValueView::HashEntryRef { .. });
        self.stack.pop();
        let val = self.stack.pop().unwrap_or(Value::NIL);
        Some(self.fetch_proxy_for_store(val).and_then(|val| {
            if missing {
                let stored = self.assign_lvalue_container(&elem, val.into_deref());
                self.stack.push(stored.unwrap_or(Ok(Value::NIL))?);
                return Ok(());
            }
            if let ValueView::ContainerRef(cell) = elem.view() {
                let val = self.element_store_through_cell(&cell, val.into_deref())?;
                let mut slot = elem.clone();
                Value::assign_element_slot(&mut slot, val.clone());
                self.stack.push(val);
                return Ok(());
            }
            // `$c[0].value = 8` ends by storing the Pair back where it was
            // read from.
            if matches!(elem.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                && crate::runtime::values_identical(&elem, &val)
            {
                self.stack.push(val);
                return Ok(());
            }
            let Some(stored) = self.store_into_aggregate_lvalue(&elem, val)? else {
                return Err(RuntimeError::assignment_ro_value(elem));
            };
            self.stack.push(stored);
            Ok(())
        }))
    }

    /// `$c[0, 1] = 5, 6` / `$c<a b> = 5, 6`: each of `keys` takes the next item
    /// of the value below the index on the stack, `Nil` once they ran out.
    // Cost: O(k + v) element stores, k = keys, v = items of the value.
    fn store_into_captured_slice(
        &mut self,
        target: &Value,
        keys: Vec<Value>,
        is_positional: bool,
    ) -> Option<Result<(), RuntimeError>> {
        let depth = self.stack.len().checked_sub(2)?;
        if Self::is_bind_index_value(&self.stack[depth]) {
            return None;
        }
        self.stack.pop();
        let val = self.stack.pop().unwrap_or(Value::NIL).into_deref();
        let stored = (|| {
            self.reify_unread_lists(&val)?;
            let mut items = crate::runtime::value_to_list(&val).into_iter();
            for key in keys {
                let item = items.next().unwrap_or(Value::NIL).into_deref();
                self.stack.extend([item, key]);
                if let Some(stored) = self.store_into_capture(target, is_positional) {
                    stored?;
                }
                self.stack.truncate(depth);
            }
            Ok(())
        })();
        self.stack.truncate(depth);
        self.stack.push(val);
        Some(stored)
    }
}

/// The keys a slice subscript of the Capture `target` names: those of a list or
/// a range, or all of them for `*`. `None` for any other subscript.
// Cost: O(k + n), k = keys, n = arguments of the Capture.
fn captured_slice_keys(target: &Value, idx: &Value, positional_key: bool) -> Option<Vec<Value>> {
    let ValueView::Capture { positional, named } = target.descalarize().view() else {
        return None;
    };
    let all = || match positional_key {
        true => (0..positional.len() as i64).map(Value::int).collect(),
        false => named
            .keys()
            .map(|key| Value::str(key.to_string()))
            .collect(),
    };
    let keys: Vec<Value> = match idx.view() {
        ValueView::Whatever => all(),
        ValueView::Array(items, _) => items.iter().map(Value::deref_container).collect(),
        // An endless range stops at the last argument.
        _ if positional_key => {
            let (from, to) = super::vm_uni_subscript::range_window(idx, positional.len())?;
            (from..to).map(Value::int).collect()
        }
        _ => return None,
    };
    keys.iter()
        .all(|key| matches!(key.view(), ValueView::Int(_) | ValueView::Str(_)))
        .then_some(keys)
}

/// The part of a Capture that a subscript addresses: the list of its
/// positionals for `[ ]`, the hash of its named arguments for `{ }`. `None` for
/// any other value.
// Cost: O(n), n = arguments of that part.
pub(crate) fn capture_part(value: &Value, is_positional: bool) -> Option<Value> {
    let held = value.deref_container();
    match held.descalarize().view() {
        ValueView::Capture { positional, .. } if is_positional => Some(Value::array_with_kind(
            Value::array_arc(positional.to_vec()),
            crate::value::ArrayKind::List,
        )),
        ValueView::Capture { named, .. } => Some(Value::hash(named.clone())),
        _ => None,
    }
}

/// The error for a `:=` to an element of the Capture `value`, `None` for
/// another value: rakudo's Capture has no `BIND-POS`, and its `BIND-KEY` names
/// the type.
// Cost: O(1).
pub(super) fn capture_bind_error(value: &Value, is_positional: bool) -> Option<RuntimeError> {
    let held = value.deref_container();
    if !matches!(held.descalarize().view(), ValueView::Capture { .. }) {
        return None;
    }
    let attrs = match is_positional {
        true => ValueMap::default(),
        false => [("target".to_string(), Value::str_from("Capture"))]
            .into_iter()
            .collect(),
    };
    Some(RuntimeError::typed("X::Bind", attrs))
}

/// The error for `:delete` on the Capture `value`, `None` for another value.
// Cost: O(1).
pub(super) fn capture_delete_error(value: &Value, kind: SubscriptKind) -> Option<RuntimeError> {
    let held = value.deref_container();
    if !matches!(held.descalarize().view(), ValueView::Capture { .. }) {
        return None;
    }
    let what = match kind {
        SubscriptKind::Positional => "elements",
        _ => "values",
    };
    Some(RuntimeError::new(format!(
        "Can not remove {what} from a Capture"
    )))
}
