//! Element-container reflection for indexed `.VAR` and stash cell reads.

use super::*;

impl Interpreter {
    /// Preserve a scalar variable's cell when it is stored in an immutable
    /// List. The ordinary Index read dereferences the cell, which is right for
    /// values but loses its identity before `.VAR` can reflect it.
    // Cost: O(1) for a single `Int` index, one call more for a `*-N`; otherwise as
    // Index.
    pub(crate) fn exec_index_var_ref_op(
        &mut self,
        is_positional: bool,
    ) -> Result<(), RuntimeError> {
        if let Some(reference) = self.take_element_reference(is_positional) {
            self.stack.push(reference);
            return Ok(());
        }
        if is_positional && self.stack.len() >= 2 {
            let n = self.stack.len();
            // `($u, 1)[*-2].VAR`: the subscript counts from the end of a List
            // already in hand, so the element is known before the read.
            if matches!(self.stack[n - 1].view(), ValueView::Sub(_))
                && let ValueView::Array(items, ArrayKind::List | ArrayKind::ItemList) =
                    self.stack[n - 2].descalarize().view()
            {
                let len = items.len() as i64;
                let subscript = self.stack[n - 1].clone();
                if let Some(index) = self.eval_whatever_code_index(&subscript, len) {
                    self.stack[n - 1] = index;
                }
            }
            // A List element holding a container keeps it; so does an
            // Array element bound straight to a value, whose read-only cell
            // stands for "no container" (`.VAR` answers the value, #18566).
            if let ValueView::Int(i) = self.stack[n - 1].view()
                && i >= 0
                && let ValueView::Array(items, kind) = self.stack[n - 2].descalarize().view()
                && let Some(element) = items.get(i as usize)
                && matches!(element.view(), ValueView::ContainerRef(_))
                && (matches!(kind, ArrayKind::List | ArrayKind::ItemList)
                    || Self::bound_value_of_element(element).is_some())
            {
                let element = element.clone();
                self.stack.truncate(n - 2);
                self.stack.push(element);
                return Ok(());
            }
        }
        // `(|@a)[0].VAR`: a Slip holds the slipped Array's containers (#23155).
        if is_positional
            && let [.., target, index] = self.stack.as_slice()
            && let ValueView::Int(i) = index.view()
            && i >= 0
            && let ValueView::Slip(items) = target.descalarize().view()
            && let Some(element) = items.get(i as usize)
            && element.is_container_ref()
        {
            let element = element.clone();
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(element);
            return Ok(());
        }
        // A `.map`/`.grep` Seq holds the cells its callback returned
        // (`.map({ %h<a> })`): a `.VAR` subscript of one keeps the cell, like an
        // Array element does above (#17094).
        if is_positional
            && self.stack.len() >= 2
            && let ValueView::Int(i) = self.stack[self.stack.len() - 1].view()
            && i >= 0
            && let ValueView::Seq(body) = self.stack[self.stack.len() - 2].descalarize().view()
            && !body.is_consumed()
        {
            let body = std::sync::Arc::clone(&body);
            body.mark_cache_requested();
            if body.needs_touch() {
                self.reify_seq_body_prefix(&body, i as usize + 1)?;
            }
            if let Some(cell) = body.live_generation().get(i as usize)
                && cell.is_container_ref()
            {
                let cell = cell.clone();
                let n = self.stack.len();
                self.stack.truncate(n - 2);
                self.stack.push(cell);
                return Ok(());
            }
        }
        // A package stash holds its `our` scalars as the variables' own cells;
        // a bind source or `.VAR` subscript of one keeps the cell, like an
        // Array element does above (#16920), and so does a hash element that
        // holds a caller's container (`hash_element_cell`).
        if !is_positional
            && self.stack.len() >= 2
            && let Some(cell) = stash_element_cell(
                &self.stack[self.stack.len() - 2],
                &self.stack[self.stack.len() - 1],
            )
            .or_else(|| {
                crate::vm::vm_hash_element_cell::hash_element_cell(
                    &self.stack[self.stack.len() - 2],
                    &self.stack[self.stack.len() - 1],
                )
            })
        {
            let n = self.stack.len();
            self.stack.truncate(n - 2);
            self.stack.push(cell);
            return Ok(());
        }
        // A Capture holds the containers it was built from.
        if let [.., target, index] = self.stack.as_slice()
            && let ValueView::Capture { positional, named } = target.descalarize().view()
            && let Some(cell) = match index.view() {
                ValueView::Int(i) if is_positional => {
                    usize::try_from(i).ok().and_then(|i| positional.get(i))
                }
                ValueView::Str(key) if !is_positional => named.get(key.as_str()),
                _ => None,
            }
            && cell.is_container_ref()
        {
            let cell = cell.clone();
            self.stack.truncate(self.stack.len() - 2);
            self.stack.push(cell);
            return Ok(());
        }
        // A mutable element's `.VAR` reflects its cell. Keep the ordinary
        // read for List/Map and bare-valued slurpy hashes: their values have
        // no Scalar element container to promote.
        let reflect_cell = self.stack.len() >= 2
            && match self.stack[self.stack.len() - 2].descalarize().view() {
                ValueView::Array(_, kind) => is_positional && kind.is_real_array(),
                ValueView::Hash(map) => {
                    !is_positional
                        && !map.bare_values
                        && map.declared_type.as_deref() != Some("Map")
                        && map.key_type.is_none()
                }
                _ => false,
            };
        if reflect_cell {
            self.exec_index_tail_elem_op(is_positional)
        } else {
            self.exec_index_op_with_positional(is_positional)
        }
    }
}

/// The shared cell a stash publishes under `key` (an `our` scalar's own
/// container), or `None` when `target` is not a stash, `key` is not a
/// single string, or the symbol is not a cell.
// Cost: O(1) expected: one hash probe.
pub(crate) fn stash_element_cell(target: &Value, key: &Value) -> Option<Value> {
    let key = match key.view() {
        ValueView::Str(s) => s.to_string(),
        _ => return None,
    };
    let target = target.descalarize();
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = target.view()
    else {
        return None;
    };
    if !crate::value::types::is_stash_class_name(class_name.as_str()) {
        return None;
    }
    let map = attributes.as_map();
    let ValueView::Hash(symbols) = map.get("symbols")?.view() else {
        return None;
    };
    let entry = symbols.get(key.as_str())?;
    if !entry.is_container_ref() {
        return None;
    }
    // The symbol's own name (`$v1`) is the cell's descriptor name, so a
    // variable bound to it reports it from `.VAR.name`.
    crate::value::name_container_cell(entry, &key);
    Some(entry.clone())
}
