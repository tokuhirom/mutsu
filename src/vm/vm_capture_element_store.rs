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
        ValueView::Array(_, kind) => !kind.is_immutable_list(),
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
        let depth = self.stack.len().checked_sub(2)?;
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
        // `$c[*-1]`: a Capture counts its positionals.
        if is_positional && matches!(self.stack[depth + 1].view(), ValueView::Sub(_)) {
            let list = match target.descalarize().view() {
                ValueView::Capture { positional, .. } => Value::array(positional.clone()),
                _ => return None,
            };
            let idx = self.stack[depth + 1].clone();
            self.stack[depth + 1] = self.resolve_whatever_index_for_target(idx, Some(&list));
        }
        let idx = &self.stack[depth + 1];
        if !matches!(idx.view(), ValueView::Int(_) | ValueView::Str(_)) {
            return None;
        }
        let elem = capture_element(target.descalarize(), idx, is_positional)?;
        if Self::is_bind_index_value(&self.stack[depth]) {
            // rakudo's Capture has no BIND-POS, and its BIND-KEY names the type.
            let attrs = match is_positional {
                true => ValueMap::default(),
                false => [("target".to_string(), Value::str_from("Capture"))]
                    .into_iter()
                    .collect(),
            };
            return Some(Err(RuntimeError::typed("X::Bind", attrs)));
        }
        let Some(elem) = elem else {
            return Some(Err(RuntimeError::assignment_ro_value(Value::NIL)));
        };
        // Proxies and entry paths have their own store machinery downstream.
        if elem.is_varref()
            || elem.is_proxy_value()
            || matches!(elem.view(), ValueView::HashEntryRef { .. })
        {
            return None;
        }
        self.stack.pop();
        let val = self.stack.pop().unwrap_or(Value::NIL);
        Some(self.fetch_proxy_for_store(val).and_then(|val| {
            if let ValueView::ContainerRef(cell) = elem.view() {
                let val = self.element_store_through_cell(&cell, val.into_deref())?;
                let mut slot = elem.clone();
                Value::assign_element_slot(&mut slot, val.clone());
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
}
