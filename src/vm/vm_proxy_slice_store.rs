//! Element stores that name several places, or a place several subscripts deep,
//! when one of the elements is bound to a `Proxy`: that element's STORE runs,
//! as it does for `@a[0] = v`, instead of the value replacing the `Proxy`.

use super::*;

/// The `Proxy` with a STORE that `slot` is bound to, directly or through the
/// variable it aliases.
// Cost: O(1) for a slot without a container; else O(c), c = the cells around it.
pub(super) fn storing_proxy(slot: &Value) -> Option<Value> {
    if !slot.holds_proxy() && !slot.is_container_ref() {
        return None;
    }
    let mut held = slot.clone();
    // Bounded, so that a cycle of cells cannot spin.
    for _ in 0..16 {
        if !held.is_container_ref() {
            break;
        }
        held = held.into_deref();
    }
    matches!(held.view(), ValueView::Proxy { storer, .. } if !storer.is_nil()).then_some(held)
}

/// The keys of a slice subscript of `target` when one of its elements is bound
/// to a `Proxy`. `None` for any other subscript, and for a nested one.
// Cost: O(k), k = keys of the slice.
fn slice_keys_over_proxy(target: &Value, index: &Value, is_positional: bool) -> Option<Vec<Value>> {
    let held = target.deref_container();
    match held.view() {
        ValueView::Array(items, _) if is_positional => {
            let keys: Vec<Value> = match index.view() {
                ValueView::Array(keys, kind) if !kind.is_itemized() => {
                    keys.iter().map(Value::deref_container).collect()
                }
                ValueView::Whatever => (0..items.len() as i64).map(Value::int).collect(),
                _ => {
                    let (from, to) = super::vm_uni_subscript::range_window(index, items.len())?;
                    // A place past the end holds no `Proxy`.
                    if !(from.max(0)..to.min(items.len() as i64)).any(|i| {
                        items
                            .get(i as usize)
                            .is_some_and(|slot| storing_proxy(slot).is_some())
                    }) {
                        return None;
                    }
                    return Some((from..to).map(Value::int).collect());
                }
            };
            let mut found = false;
            for key in &keys {
                let ValueView::Int(i) = key.view() else {
                    return None;
                };
                found = found
                    || usize::try_from(i)
                        .ok()
                        .and_then(|i| items.get(i))
                        .is_some_and(|slot| storing_proxy(slot).is_some());
            }
            found.then_some(keys)
        }
        ValueView::Hash(map) if !is_positional => {
            let ValueView::Array(keys, kind) = index.view() else {
                return None;
            };
            if kind.is_itemized() {
                return None;
            }
            let keys: Vec<Value> = keys.iter().map(Value::deref_container).collect();
            let mut found = false;
            for key in &keys {
                let ValueView::Str(name) = key.view() else {
                    return None;
                };
                found = found
                    || map
                        .get(name.as_str())
                        .is_some_and(|slot| storing_proxy(slot).is_some());
            }
            found.then_some(keys)
        }
        _ => None,
    }
}

impl Interpreter {
    /// `@a[0, 1] = 5, 6` / `%h<a b> = 5, 6` where an element of the slice is
    /// bound to a `Proxy`, with the value and the index on the stack: each
    /// element is stored on its own. `false`, the stack untouched, for any
    /// other store.
    // Cost: O(k) without such an element, k = keys of the slice; else k element
    // stores.
    pub(super) fn try_slice_store_over_proxy(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        is_positional: bool,
        slot: Option<u32>,
        target: &Value,
    ) -> Result<bool, RuntimeError> {
        let [.., value, index] = self.stack.as_slice() else {
            return Ok(false);
        };
        if matches!(index.view(), ValueView::Int(_) | ValueView::Str(_))
            || Self::is_bind_index_value(value)
        {
            return Ok(false);
        }
        let Some(keys) = slice_keys_over_proxy(target, index, is_positional) else {
            return Ok(false);
        };
        self.stack.pop();
        let value = self.stack.pop().unwrap_or(Value::NIL);
        let mut values = Vec::with_capacity(keys.len());
        // Every value is read before the first store: `@a[0, 1] = @a[1, 0]`.
        for item in self
            .assignment_rhs_values_bounded(&value, keys.len())?
            .into_iter()
            .take(keys.len())
        {
            values.push(self.fetch_proxy_for_store(item)?.into_deref());
        }
        let depth = self.stack.len();
        let mut values = values.into_iter();
        let mut stored = Vec::with_capacity(keys.len());
        for key in keys {
            self.stack
                .extend([values.next().unwrap_or(Value::NIL), key]);
            self.store_named_element(code, name_idx, is_positional, slot)?;
            stored.push(self.stack.pop().unwrap_or(Value::NIL));
            self.stack.truncate(depth);
        }
        self.stack.push(Value::array(stored));
        Ok(true)
    }

    /// Store `value` in the element `key` of `row` when that is bound to a
    /// `Proxy`. `false`, with nothing run, for any other element.
    // Cost: O(1) expected without a `Proxy`; else its STORE.
    pub(super) fn store_through_bound_proxy(
        &mut self,
        row: &Value,
        key: &Value,
        is_positional: bool,
        value: &Value,
    ) -> Result<bool, RuntimeError> {
        let Some(existing) = Self::existing_element_container(row, key, is_positional) else {
            return Ok(false);
        };
        let Some(proxy) = storing_proxy(&existing) else {
            return Ok(false);
        };
        loan_env!(self, store_proxy_lvalue(&proxy, value.clone()))?;
        Ok(true)
    }
}
