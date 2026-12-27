//! A chained store that passes a value which is one item to a positional
//! subscript: `@a[0][0] = 5` with a hash or a `3` in `@a[0]` (#18960, #24163).
//!
//! rakudo stores through `AT-POS`, and index 0 of such a value is the
//! container that holds it. So a `[0]` over it adds nothing to the chain:
//! `@a[0][0] = 5` is `@a[0] = 5`, and `@a[0][0]<x> = 5` is `@a[0]<x> = 5`.
//! This file drops those subscripts and hands the shorter chain to the store
//! of its length. It also turns a closing `*` into the positions it covers.

use super::vm_one_item_subscript::{OneItemStore, empty_slice_value};
use super::*;

/// What a subscript of a chain is applied to.
pub(super) enum Step {
    Value(Value),
    /// No element, or an undefined one.
    Undefined,
    /// Something this file does not look into.
    Unknown,
}

/// The shorter chain that stores the same (root level first).
pub(super) struct ReducedChain {
    pub(super) indices: Vec<Value>,
    pub(super) positional: Vec<bool>,
    /// The first levels of the written chain are the levels of this one.
    pub(super) is_prefix: bool,
    /// The last subscript is one the opcodes for a chain do not implement: a
    /// slice of a List, or one with no end.
    pub(super) through_values: bool,
    pub(super) value: Value,
}

impl ReducedChain {
    /// The chain that addresses no container: only `value` is left.
    // Cost: O(1).
    fn nothing(value: Value) -> Self {
        Self {
            indices: Vec::new(),
            positional: Vec::new(),
            is_prefix: false,
            through_values: true,
            value,
        }
    }
}

impl Interpreter {
    /// Store `value` through `variable[indices[0]][indices[1]]...` (root level
    /// first) when a subscript of the chain is applied to one item, or the
    /// last is a `*`. `None` when the chain is to be stored as written; else
    /// the stored value is left on the stack.
    // Cost: O(d), d = subscripts, plus the shorter store; O(e) more for a
    // closing `*`, e = elements it covers.
    pub(super) fn store_past_one_items(
        &mut self,
        code: &CompiledCode,
        variable: (u32, Option<u32>),
        root: Value,
        (indices, positional): (&[Value], &[bool]),
        flags_idx: Option<u32>,
        value: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        if indices.len() != positional.len() || !positional.contains(&true) {
            return None;
        }
        let chain = match self.chain_past_one_items(&root, indices, positional, value) {
            Ok(chain) => chain?,
            Err(err) => return Some(Err(err)),
        };
        Some(self.store_reduced_chain(code, variable, root, flags_idx, chain))
    }

    /// Store what `chain` holds, by the opcode for its length if there is one.
    /// `flags_idx`: the constant with the kinds of the written subscripts.
    // Cost: O(d), d = subscripts, plus the store.
    pub(super) fn store_reduced_chain(
        &mut self,
        code: &CompiledCode,
        (name_idx, target_slot): (u32, Option<u32>),
        root: Value,
        flags_idx: Option<u32>,
        chain: ReducedChain,
    ) -> Result<(), RuntimeError> {
        let depth = chain.indices.len();
        if chain.through_values && depth == 0 {
            self.stack.push(chain.value);
            return Ok(());
        }
        if depth == 0 {
            return self.store_index_zero_into_var(code, name_idx, target_slot, 0, chain.value);
        }
        if chain.through_values || depth > 2 && !(chain.is_prefix && flags_idx.is_some()) {
            return self.store_through_values(code, root, chain);
        }
        // Stack (bottom to top): value, the deepest index, ..., the root's.
        self.stack.push(chain.value);
        self.stack.extend(chain.indices.into_iter().rev());
        match (depth, flags_idx) {
            (1, _) => self.exec_index_assign_expr_named_op(
                code,
                name_idx,
                chain.positional[0],
                target_slot,
                false,
            ),
            (2, _) => self.exec_index_assign_expr_nested_op(
                code,
                name_idx,
                chain.positional[1],
                chain.positional[0],
                target_slot,
            ),
            (_, flags_idx) => self.exec_index_assign_deep_nested_op(
                code,
                name_idx,
                depth as u32,
                flags_idx.unwrap_or_default(),
                target_slot,
            ),
        }
    }

    /// The chain without the subscripts applied to one item; `None` when
    /// there is none and it closes with no `*`.
    // Cost: O(d), d = subscripts; O(e) more for a closing `*`, e = elements.
    fn chain_past_one_items(
        &mut self,
        root: &Value,
        indices: &[Value],
        positional: &[bool],
        value: &Value,
    ) -> Result<Option<ReducedChain>, RuntimeError> {
        let last = indices.len() - 1;
        let mut kept: Vec<usize> = Vec::with_capacity(indices.len());
        let mut stored = value.clone();
        let mut current = Step::Value(root.clone());
        let mut closing = None;
        let mut through_values = false;
        // The item last stepped to is a value that sits in no container.
        let mut bare = false;
        for level in 0..=last {
            let index = &indices[level];
            let held = match &current {
                Step::Unknown => break,
                Step::Undefined => None,
                Step::Value(value) => Some(value.deref_container().descalarize().clone())
                    .filter(crate::runtime::types::value_is_defined),
            };
            let one_item = positional[level]
                && !matches!(index.view(), ValueView::Str(_) | ValueView::Package(_))
                && held.as_ref().is_some_and(|held| {
                    held.is_one_element_under_positional_subscript()
                        || self.instance_is_one_item(held)
                });
            if let (true, Some(held)) = (one_item, &held) {
                if Self::is_bind_index_value(value) {
                    return Err(RuntimeError::bind_lhs());
                }
                match self.one_item_store_target(held, index)? {
                    OneItemStore::Item if bare && level == last => {
                        return Err(self.assignment_ro_error_for(held.clone()));
                    }
                    OneItemStore::Slice(1..) if bare && level == last => {
                        return Err(RuntimeError::new("Cannot assign to an immutable value"));
                    }
                    OneItemStore::Item => {}
                    // `$x[0,][0]`: a List of the item, left to the store.
                    OneItemStore::Slice(_) | OneItemStore::Pairs if level < last => {
                        return Ok(None);
                    }
                    OneItemStore::Slice(1) => {
                        let first = crate::runtime::utils::value_to_list(&stored.into_deref());
                        stored = first.into_iter().next().unwrap_or(Value::NIL);
                    }
                    // `*` over an empty hash covers no place.
                    OneItemStore::Slice(0) => {
                        return Ok(Some(ReducedChain::nothing(empty_slice_value())));
                    }
                    OneItemStore::Slice(_) | OneItemStore::Pairs => {
                        return Err(RuntimeError::new("Cannot assign to an immutable value"));
                    }
                }
                continue;
            }
            kept.push(level);
            if level == last {
                if positional[level] && level > 0 && !Self::is_bind_index_value(value) {
                    if matches!(index.view(), ValueView::Whatever) {
                        let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(root);
                        closing = positions_of_all(held.as_ref());
                    }
                    let slices = closing.is_some()
                        || matches!(index.view(), ValueView::Array(..))
                        || index.is_range();
                    through_values = match held.as_ref().map(Value::view) {
                        Some(ValueView::Array(_, kind)) if slices => !kind.is_real_array()
                            || index.is_range()
                                && crate::vm::vm_var_assign_index_named::finite_int_range_as_list(
                                    index,
                                )
                                .is_none(),
                        _ => false,
                    };
                }
                break;
            }
            bare = {
                let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(root);
                held.as_ref()
                    .is_some_and(|held| element_is_bare(held, index))
            };
            current = match held {
                Some(held) => self.chain_step(root, &held, index, positional[level])?,
                None => Step::Undefined,
            };
        }
        // An unknown step ends the walk: what follows is kept as written.
        if matches!(current, Step::Unknown) {
            let from = kept.last().map_or(0, |level| level + 1);
            kept.extend(from..=last);
        }
        if kept.len() == indices.len() && closing.is_none() && !through_values {
            return Ok(None);
        }
        let mut chain = ReducedChain {
            is_prefix: kept.iter().enumerate().all(|(at, level)| at == *level),
            indices: kept.iter().map(|level| indices[*level].clone()).collect(),
            positional: kept.iter().map(|level| positional[*level]).collect(),
            through_values,
            value: stored,
        };
        if let (Some(all), Some(index)) = (closing, chain.indices.last_mut()) {
            *index = all;
        }
        Ok(Some(chain))
    }

    /// What `container[index]` or `container{index}` holds, `container` being
    /// `root` or a level below it.
    // Cost: O(1) for a plain index of an Array or a Hash; else as the read.
    pub(super) fn chain_step(
        &mut self,
        root: &Value,
        container: &Value,
        index: &Value,
        positional: bool,
    ) -> Result<Step, RuntimeError> {
        let (plain_index, looked_into) = match container.view() {
            ValueView::Array(..) => (matches!(index.view(), ValueView::Int(_)), positional),
            ValueView::Hash(map) => (
                map.key_type.is_none()
                    && matches!(index.view(), ValueView::Str(_) | ValueView::Int(_)),
                !positional,
            ),
            _ => return Ok(Step::Unknown),
        };
        if !looked_into {
            return Ok(Step::Unknown);
        }
        let element = if plain_index {
            let _structure = crate::vm::vm_var_deferred_token::chain_read_guard(root);
            Self::existing_element_container(container, index, positional)
        } else if matches!(
            index.view(),
            ValueView::Whatever | ValueView::Array(..) | ValueView::Junction { .. }
        ) || index.is_range()
        {
            return Ok(Step::Unknown);
        } else {
            self.stack.push(container.clone());
            self.stack.push(index.clone());
            self.exec_index_op_with_positional(positional)?;
            self.stack.pop()
        };
        Ok(match element {
            Some(element) if element.is_proxy_value() => Step::Unknown,
            Some(element)
                if crate::runtime::types::value_is_defined(&element.deref_container()) =>
            {
                Step::Value(element)
            }
            _ => Step::Undefined,
        })
    }

    /// Store through a chain of three or more subscripts that has no opcode
    /// operands of its own, one element container after the other.
    // Cost: O(d), d = subscripts.
    fn store_through_values(
        &mut self,
        code: &CompiledCode,
        root: Value,
        chain: ReducedChain,
    ) -> Result<(), RuntimeError> {
        let last = chain.indices.len() - 1;
        self.stack.push(root.into_deref());
        for (level, index) in chain.indices.into_iter().enumerate() {
            self.stack.push(index);
            if level < last {
                self.exec_index_autovivify_lazy_op_raw_list_elem(
                    false,
                    chain.positional[level],
                    true,
                )?;
            }
        }
        self.stack.push(chain.value);
        self.exec_index_assign_generic_op(code, chain.positional[last])
    }
}

/// The positions a closing `*` covers in `target`: those of its elements, or
/// 0 when there is no value yet. `None` for a value that is no plain array.
// Cost: O(e), e = elements.
fn positions_of_all(target: Option<&Value>) -> Option<Value> {
    let count = match target.map(Value::view) {
        None => 1,
        Some(ValueView::Array(items, _)) => items.items().len() as i64,
        Some(_) => return None,
    };
    Some(Value::array((0..count).map(Value::int).collect()))
}

/// `container[index]` or `container{index}` holds a value with no container
/// around it: an element of a List or a Map, or one bound to a value.
// Cost: O(1).
fn element_is_bare(container: &Value, index: &Value) -> bool {
    let (element, immutable) = match (container.view(), index.view()) {
        (ValueView::Array(items, kind), ValueView::Int(at)) => (
            usize::try_from(at)
                .ok()
                .and_then(|at| items.items().get(at).cloned()),
            !kind.is_real_array(),
        ),
        (ValueView::Hash(map), ValueView::Str(key)) => (
            map.get(key.as_str()).cloned(),
            map.declared_type.as_deref() == Some("Map") || map.bare_values,
        ),
        _ => return false,
    };
    element.is_some_and(|element| match element.view() {
        ValueView::ContainerRef(cell) => {
            cell.readonly_kind() == Some(crate::ast::ReadonlyKind::Immutable)
        }
        ValueView::Scalar(_) => false,
        _ => immutable && !element.is_proxy_value(),
    })
}
