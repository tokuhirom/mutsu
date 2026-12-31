//! An element store whose target is a buffer, or a value that is no aggregate
//! at all, however it was reached: a variable, an accessor (`$p.b[0] = 7`) or
//! any other expression (`f()[0] = 7`).

use super::*;
use crate::opcode::compound_store_sites::CompoundStore;
use crate::vm::vm_var_assign_index_named::is_bare_scalar;
use crate::vm::vm_var_assign_ops::autoviv_alloc_error;

/// Store `elem` as element `pos` of the buffer in `attributes`, growing it with
/// zeros up to there. An index too large to grow to is an error.
// Cost: O(1) amortized, plus the elements the buffer grows by.
pub(crate) fn store_buf_elem(
    attributes: &crate::value::InstanceAttrs,
    pos: usize,
    elem: &Value,
) -> Result<(), RuntimeError> {
    match crate::value::value_buf::try_set_buf_elem(attributes, pos, elem) {
        Some(false) => Err(autoviv_alloc_error(pos.saturating_add(1))),
        _ => Ok(()),
    }
}

impl Interpreter {
    /// Store `val` at `idx` of the `Buf` of class `class` whose storage is
    /// `attributes`, growing it as needed. Answers what the assignment yields.
    // Cost: O(k + g), k = elements stored, g = elements the buffer grows by.
    pub(super) fn store_buffer_elements(
        &mut self,
        class: &str,
        attributes: &crate::value::InstanceAttrs,
        idx: &Value,
        val: Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        // #7556: a Buf/Blob does Positional, not Associative — an
        // associative subscript store (`$buf<a> = 5`, `$buf{"a"} = 5`)
        // never reaches an element store in rakudo, regardless of
        // whether the key happens to look numeric; it answers the
        // Any.ASSIGN-KEY protocol error instead of "Index out of
        // range" (the message the code below produces when the key
        // fails to parse as a positional index).
        if !is_positional {
            return Err(RuntimeError::new(format!(
                "Type {} does not support associative indexing.",
                class
            )));
        }
        if crate::runtime::utils::is_blob_like_class(class) {
            return Err(crate::runtime::buf_elements::blob_store_refusal(
                attributes,
                single_position(idx),
            ));
        }
        // A finite Range subscript is a slice, exactly like a comma
        // list: expand it to the index list the slice arm consumes.
        // Without this `$buf[$i ..^ $i + 8] = @bytes` (Digest::SHA3's
        // `store64` write-back) reached the scalar arm, failed
        // `index_to_usize`, and reported "Index out of range" — while
        // the equivalent `$buf[@idx]` worked.
        let idx = match idx.view() {
            ValueView::Range(_, b)
            | ValueView::RangeExcl(_, b)
            | ValueView::RangeExclStart(_, b)
            | ValueView::RangeExclBoth(_, b)
                if b != i64::MAX =>
            {
                Value::array(crate::runtime::utils::value_to_list(idx))
            }
            _ => idx.clone(),
        };
        if let ValueView::Array(keys, ..) = idx.view() {
            let vals = self.assignment_rhs_values(&val)?;
            let indices = keys
                .iter()
                .map(|k| {
                    crate::vm::vm_var_multidim_helpers::index_to_usize(k)
                        .ok_or_else(|| RuntimeError::new("Index out of range"))
                })
                .collect::<Result<Vec<_>, _>>()?;
            let max_idx = indices.iter().copied().max().unwrap_or(0);
            let mut elems = Vec::with_capacity(indices.len());
            for i in 0..indices.len() {
                let elem = self.auto_fetch_proxy(vals.get(i).unwrap_or(&Value::NIL))?;
                if let Some(refusal) =
                    crate::runtime::native_pos_ref::buf_element_refusal(class, &elem)
                {
                    return Err(refusal);
                }
                elems.push(elem);
            }
            if !indices.is_empty()
                && crate::value::value_buf::buf_len_or_zero(attributes) <= max_idx
                && crate::value::value_buf::resize_buf(attributes, max_idx + 1) == Some(false)
            {
                return Err(autoviv_alloc_error(max_idx + 1));
            }
            for (elem, &pos) in elems.iter().zip(&indices) {
                // Stored unconverted: the encoding masks to the node's own
                // element width (a Buf[uint64] element must keep all 8
                // bytes) and does the coercion. Pre-converting with `to_int`
                // would saturate a `uint64` element above `i64::MAX` at
                // `0x7FFF_FFFF_FFFF_FFFF`.
                store_buf_elem(attributes, pos, elem)?;
            }
            // The slice-assignment expression yields the values AS
            // STORED (width-masked by the encoding): read them back
            // (`($b[0,1] = 300, -1)` is `(44, 255)` on a buf8).
            let assigned = if crate::value::value_buf::has_buf_elems(attributes) {
                indices
                    .iter()
                    .map(|&pos| {
                        crate::value::value_buf::buf_elem_at(attributes, pos).unwrap_or(Value::NIL)
                    })
                    .collect::<Vec<_>>()
            } else {
                Vec::new()
            };
            Ok(Value::array(assigned))
        } else if let Some(pos) = crate::vm::vm_var_multidim_helpers::index_to_usize(&idx) {
            // Full-width element value, stored unconverted, as above.
            let elem = self.auto_fetch_proxy(&val)?;
            if let Some(refusal) = crate::runtime::native_pos_ref::buf_element_refusal(class, &elem)
            {
                return Err(refusal);
            }
            store_buf_elem(attributes, pos, &elem)?;
            Ok(val)
        } else {
            Err(RuntimeError::new("Index out of range"))
        }
    }

    /// `f()[0] = v` where the target holds a buffer or a value that is no
    /// aggregate: a buffer stores the element, a scalar's index 0 is the
    /// container holding it, and every other store is refused. `None` for a
    /// target of any other kind.
    // Cost: O(k + g) for a buffer (`store_buffer_elements`), else O(1) besides
    // the assignment.
    pub(crate) fn store_into_plain_value(
        &mut self,
        target: &Value,
        idx: &Value,
        val: &Value,
        is_positional: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        let held = target.deref_container();
        let held = held.descalarize();
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = held.view()
            && crate::runtime::buf_elements::is_buffer_with_elements(held)
        {
            let whole = is_positional && matches!(idx.view(), ValueView::Whatever);
            let len = crate::value::value_buf::buf_len_or_zero(&attributes);
            let idx = if whole {
                Value::array((0..len as i64).map(Value::int).collect())
            } else {
                let idx = self
                    .resolve_generic_range_for_assign(idx, len)
                    .unwrap_or_else(|| idx.clone());
                self.resolve_whatever_index_for_target(idx, Some(held))
            };
            let attributes = attributes.clone();
            return Some(self.store_buffer_elements(
                class_name.as_str(),
                &attributes,
                &idx,
                val.clone(),
                is_positional,
            ));
        }
        if matches!(target.view(), ValueView::Package(_)) {
            return Some(Err(self.assignment_ro_error_for(target.clone())));
        }
        if !crate::runtime::types::value_is_defined(held) {
            return None;
        }
        let refusal = self.scalar_subscript_protocol_error(held, is_positional)?;
        if !is_positional {
            return Some(Err(refusal));
        }
        Some(match single_position(idx) {
            None => Err(RuntimeError::immutable_value()),
            Some(0) => self
                .assign_lvalue_container(target, val.clone())
                .unwrap_or(Err(refusal))
                .map(|_| val.clone()),
            Some(at) => Err(RuntimeError::out_of_range("Index", Value::int(at), "0..0")),
        })
    }

    /// The index of a store into `target`, the value of an expression, with
    /// what depends on its number of elements resolved: `*-1`, `*`, `1..*`.
    // Cost: O(1) for a plain index; O(k) for a slice, k = its elements.
    pub(crate) fn computed_store_index(
        &mut self,
        idx: Value,
        target: &Value,
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        if matches!(idx.view(), ValueView::Int(_) | ValueView::Str(_)) {
            return Ok(idx);
        }
        let held = target.deref_container();
        let held = held.descalarize();
        if !is_positional {
            if matches!(idx.view(), ValueView::Whatever)
                && matches!(held.view(), ValueView::Hash(_))
            {
                return Err(every_key_store_error());
            }
            return Ok(idx);
        }
        if !matches!(held.view(), ValueView::Array(..)) {
            return Ok(idx);
        }
        let counts = |v: &Value| matches!(v.view(), ValueView::Sub(_));
        let idx = match idx.view() {
            ValueView::Array(keys, kind) if !kind.is_itemized() && keys.iter().any(counts) => {
                let keys = keys
                    .iter()
                    .cloned()
                    .map(|key| self.counted_index(key, held))
                    .collect::<Result<Vec<_>, _>>()?;
                Value::array(keys)
            }
            _ => self.counted_index(idx, held)?,
        };
        Ok(match idx.view() {
            ValueView::Range(_, end)
            | ValueView::RangeExcl(_, end)
            | ValueView::RangeExclStart(_, end)
            | ValueView::RangeExclBoth(_, end)
                if end != i64::MAX =>
            {
                Value::array(crate::runtime::utils::value_to_list(&idx))
            }
            _ => idx,
        })
    }

    /// `idx` resolved against the elements of `held`; one that `*` counts to
    /// before the first element is refused.
    // Cost: O(1), O(n) for `*` or an open Range, n = elements of `held`.
    fn counted_index(&mut self, idx: Value, held: &Value) -> Result<Value, RuntimeError> {
        let counted = matches!(idx.view(), ValueView::Sub(_));
        let idx = self.resolve_whatever_index_for_target(idx, Some(held));
        match idx.view() {
            ValueView::Int(at) if counted && at < 0 => {
                Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(at))
            }
            _ => Ok(idx),
        }
    }

    /// `$x[0]++` where the variable `raw` was read from holds a defined value
    /// that is no aggregate: the values before and after the step, or the
    /// refusal of an index that names no container. `None` for a variable
    /// holding anything else.
    // Cost: O(1) besides the step and the assignment.
    pub(super) fn step_plain_value(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        raw: &Value,
        idx: &Value,
        is_positional: bool,
        step: CompoundStore,
    ) -> Option<Result<(Value, Value), RuntimeError>> {
        if !raw.with_deref(|held| is_bare_scalar(held.descalarize())) {
            return None;
        }
        let held = raw.deref_container();
        let held = held.descalarize();
        if !is_positional {
            return self.scalar_subscript_protocol_error(held, false).map(Err);
        }
        let at = single_position(idx)?;
        if at != 0 {
            return Some(Err(RuntimeError::out_of_range(
                "Index",
                Value::int(at),
                "0..0",
            )));
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if self
            .check_readonly_for_modify_sym(name, code.const_sym(name_idx))
            .is_err()
        {
            let op = step.step_routine().unwrap_or_default();
            return Some(Err(
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(op, Some(held)),
            ));
        }
        Some(self.step_index_zero(code, name_idx, slot, held, step))
    }

    // Cost: O(1) besides the step and the assignment.
    pub(super) fn step_index_zero(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
        held: &Value,
        step: CompoundStore,
    ) -> Result<(Value, Value), RuntimeError> {
        let new_val = if matches!(
            step,
            CompoundStore::PreIncrement | CompoundStore::PostIncrement
        ) {
            self.increment_value_smart(held)?
        } else {
            self.decrement_value_smart(held)?
        };
        self.store_index_zero_into_var(code, name_idx, slot, 0, new_val.clone())?;
        self.stack.pop();
        Ok((held.clone(), new_val))
    }
}

/// The position a subscript that is no slice names.
// Cost: O(1).
fn single_position(index: &Value) -> Option<i64> {
    let index = index.deref_container();
    match index.view() {
        ValueView::Array(_, kind) if !kind.is_itemized() => None,
        ValueView::Seq(_) | ValueView::Slip(_) | ValueView::Whatever => None,
        _ if index.is_range() => None,
        _ => Some(crate::runtime::to_int(&index)),
    }
}

/// What `%h{*} = ...` dies with: the keys of a hash have no order to assign
/// across.
// Cost: O(1).
pub(crate) fn every_key_store_error() -> RuntimeError {
    RuntimeError::new("Cannot assign to *, as the order of keys is non-deterministic")
}

impl Interpreter {
    /// Whether `target` is an object whose class answers its own subscripts.
    // Cost: O(1) for no object, else one method lookup.
    pub(super) fn is_subscripted_object(&mut self, target: &Value, positional: bool) -> bool {
        let ValueView::Instance { class_name, .. } = target.view() else {
            return false;
        };
        let at = if positional { "AT-POS" } else { "AT-KEY" };
        self.has_user_method(class_name.as_str(), at)
    }

    /// Refuse the store `...{*} = v` whose last subscript is `leaf`, with `v`
    /// on top of the stack; `:=` names the key `*`.
    // Cost: O(1).
    pub(super) fn refuse_every_key_store(
        &self,
        leaf: &Value,
        positional: bool,
    ) -> Result<(), RuntimeError> {
        if !positional
            && matches!(leaf.view(), ValueView::Whatever)
            && !self.stack.last().is_some_and(Self::is_bind_index_value)
        {
            return Err(every_key_store_error());
        }
        Ok(())
    }
}
