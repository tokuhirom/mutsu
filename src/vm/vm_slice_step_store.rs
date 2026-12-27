//! A chained store with a slice before its last subscript:
//! `%h<a b>[1]<x> = 5`, `%h<a b><x> = 5` (#24736).
//!
//! A slice answers a List of the containers of the elements it names. So a
//! `[ ]` after it picks some of those keys, and the store goes on from the
//! picked element: `%h<a b>[1]<x> = 5` is `%h<b><x> = 5`. A `{ }` after it is
//! refused, since a List has no keys. This file turns such a chain into the
//! chain without the slice. A Junction there stores once per value.

use super::vm_one_item_chain::{ReducedChain, Step};
use super::vm_var_assign_index_named::finite_int_range_as_list;
use super::*;

/// The keys or positions `index` lists; `None` for one that names a single
/// element, and for one with no end.
// Cost: O(k), k = keys.
fn listed_keys(index: &Value, positional: bool) -> Option<Vec<Value>> {
    let range = positional
        .then(|| finite_int_range_as_list(index))
        .flatten();
    match range.as_ref().unwrap_or(index).view() {
        ValueView::Array(keys, _) => Some(keys.items().to_vec()),
        _ => None,
    }
}

/// `index` is a slice, whatever it names.
// Cost: O(1).
fn is_slice(index: &Value, positional: bool) -> bool {
    matches!(index.view(), ValueView::Array(..) | ValueView::Whatever)
        || positional && index.is_range()
}

fn key_list(keys: Vec<Value>) -> Value {
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(keys)),
        crate::value::ArrayKind::List,
    )
}

impl Interpreter {
    /// Store `value` through `variable[indices[0]][indices[1]]...` (root level
    /// first) when a subscript before the last is a slice or a Junction.
    /// `None` when there is none, or one this file does not look into; else
    /// the stored value is left on the stack.
    // Cost: O(d * k), d = subscripts, k = keys of a slice, plus the store of
    // the chain without the slice (one per value of a Junction).
    pub(super) fn store_past_slice_steps(
        &mut self,
        code: &CompiledCode,
        variable: (u32, Option<u32>),
        root: &Value,
        (indices, positional): (&[Value], &[bool]),
        value: &Value,
    ) -> Option<Result<(), RuntimeError>> {
        let last = indices.len().checked_sub(1)?;
        if indices.len() != positional.len() || Self::is_bind_index_value(value) {
            return None;
        }
        if let Some(at) =
            (0..last).find(|at| matches!(indices[*at].view(), ValueView::Junction { .. }))
            && let ValueView::Junction { values, .. } = indices[at].view()
        {
            let values = values.as_ref().clone();
            for one in values {
                let mut indices = indices.to_vec();
                indices[at] = one;
                let chain = ReducedChain {
                    is_prefix: false,
                    through_values: false,
                    positional: positional.to_vec(),
                    value: value.clone(),
                    indices,
                };
                if let Err(err) =
                    self.store_reduced_chain(code, variable, root.clone(), None, chain)
                {
                    return Some(Err(err));
                }
                self.stack.pop();
            }
            self.stack.push(value.clone());
            return Some(Ok(()));
        }
        // A closure (`@a[1..*-1][0] = 9`) may compute a slice.
        if !(0..last).any(|at| {
            is_slice(&indices[at], positional[at])
                || positional[at] && matches!(indices[at].view(), ValueView::Sub(_))
        }) {
            return None;
        }
        let chain = match self.chain_past_slices(root, indices, positional, value) {
            Ok(chain) => chain?,
            Err(err) => return Some(Err(err)),
        };
        Some(self.store_reduced_chain(code, variable, root.clone(), None, chain))
    }

    /// The chain without the slices before its last subscript.
    // Cost: O(d * k), d = subscripts, k = keys of a slice.
    fn chain_past_slices(
        &mut self,
        root: &Value,
        indices: &[Value],
        positional: &[bool],
        value: &Value,
    ) -> Result<Option<ReducedChain>, RuntimeError> {
        let last = indices.len() - 1;
        let mut kept: Vec<(Value, bool)> = Vec::with_capacity(indices.len());
        for (level, index) in indices.iter().enumerate() {
            let sliced = kept
                .last()
                .is_some_and(|(index, kind)| is_slice(index, *kind));
            if !sliced {
                let computed = match index.view() {
                    ValueView::Sub(_) if positional[level] && level < last => self
                        .array_after(root, &kept)?
                        .map(|array| {
                            self.resolve_whatever_index_for_target(index.clone(), Some(&array))
                        })
                        .filter(|computed| is_slice(computed, true)),
                    _ => None,
                };
                kept.push((computed.unwrap_or_else(|| index.clone()), positional[level]));
                continue;
            }
            if !positional[level] {
                return Err(RuntimeError::new(
                    "Type List does not support associative indexing.",
                ));
            }
            let Some((slice, kind)) = kept.pop() else {
                return Ok(None);
            };
            let keys = match listed_keys(&slice, kind) {
                Some(keys) => keys,
                None => match self.keys_of_all(root, &kept, &slice)? {
                    Some(keys) => keys,
                    None => return Ok(None),
                },
            };
            let index = &match index.view() {
                ValueView::Sub(_) => {
                    let all = key_list(keys.clone());
                    self.resolve_whatever_index_for_target(index.clone(), Some(&all))
                }
                _ => index.clone(),
            };
            let picked = match index.view() {
                ValueView::Whatever => key_list(keys),
                ValueView::Int(at) => {
                    match usize::try_from(at).ok().and_then(|at| keys.get(at)) {
                        Some(key) => key.clone(),
                        // The store of the last subscript has its own error.
                        None if level == last
                            && level == 1
                            && (!kind
                                || matches!(indices[0].view(), ValueView::Array(..))
                                || finite_int_range_as_list(&indices[0]).is_some()) =>
                        {
                            return Ok(None);
                        }
                        None if level == last && kind => {
                            let selected = self.selected_elements(root, &kept, &keys)?;
                            return Err(RuntimeError::assignment_ro_value(key_list(selected)));
                        }
                        None => return Err(RuntimeError::assignment_ro_nil()),
                    }
                }
                _ => {
                    let Some(positions) = listed_keys(index, true) else {
                        return Ok(None);
                    };
                    let picked: Option<Vec<Value>> = positions
                        .iter()
                        .map(|at| match at.view() {
                            ValueView::Int(at) => usize::try_from(at)
                                .ok()
                                .and_then(|at| keys.get(at))
                                .cloned(),
                            _ => None,
                        })
                        .collect();
                    match picked {
                        Some(picked) => key_list(picked),
                        None => return Ok(None),
                    }
                }
            };
            kept.push((picked, kind));
        }
        // No closure computed a slice.
        if kept.len() == indices.len() {
            return Ok(None);
        }
        let (indices, positional) = kept.into_iter().unzip();
        Ok(Some(ReducedChain {
            indices,
            positional,
            is_prefix: false,
            through_values: false,
            value: value.clone(),
        }))
    }

    /// What `*` or an endless range lists in the container that the subscripts
    /// `before` it lead to; `None` for another subscript or a container of
    /// another kind.
    // Cost: O(d + e), d = subscripts before it, e = elements.
    fn keys_of_all(
        &mut self,
        root: &Value,
        before: &[(Value, bool)],
        index: &Value,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let all = matches!(index.view(), ValueView::Whatever);
        if !all && !index.is_range() {
            return Ok(None);
        }
        let container = match self.container_after(root, before)? {
            Step::Value(container) => container,
            Step::Undefined => return Ok(Some(Vec::new())),
            Step::Unknown => return Ok(None),
        };
        Ok(match container.view() {
            ValueView::Array(items, _) if all => {
                Some((0..items.items().len() as i64).map(Value::int).collect())
            }
            ValueView::Array(items, _) => {
                crate::runtime::utils::expand_unbounded_range_dim(index, items.items().len())
            }
            ValueView::Hash(map) if all && map.key_type.is_none() => Some(
                map.keys()
                    .map(|key| Value::str_from(key.as_str()))
                    .collect(),
            ),
            _ => None,
        })
    }

    /// The container that the subscripts `before` lead to from `root`.
    // Cost: O(d), d = subscripts.
    fn container_after(
        &mut self,
        root: &Value,
        before: &[(Value, bool)],
    ) -> Result<Step, RuntimeError> {
        let mut container = root.deref_container().descalarize().clone();
        for (index, positional) in before {
            container = match self.chain_step(root, &container, index, *positional)? {
                Step::Value(value) => value.deref_container().descalarize().clone(),
                other => return Ok(other),
            };
        }
        Ok(Step::Value(container))
    }

    /// [`Self::container_after`] when it is an Array.
    // Cost: O(d), d = subscripts.
    fn array_after(
        &mut self,
        root: &Value,
        before: &[(Value, bool)],
    ) -> Result<Option<Value>, RuntimeError> {
        Ok(match self.container_after(root, before)? {
            Step::Value(array) if matches!(array.view(), ValueView::Array(..)) => Some(array),
            _ => None,
        })
    }

    /// The elements at `positions` of the Array that the subscripts `before`
    /// lead to, for an error that names them.
    // Cost: O(d + k), d = subscripts, k = positions.
    fn selected_elements(
        &mut self,
        root: &Value,
        before: &[(Value, bool)],
        positions: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        let Some(array) = self.array_after(root, before)? else {
            return Ok(Vec::new());
        };
        let ValueView::Array(items, _) = array.view() else {
            return Ok(Vec::new());
        };
        Ok(positions
            .iter()
            .map(|at| {
                at.as_int()
                    .and_then(|at| usize::try_from(at).ok())
                    .and_then(|at| items.items().get(at))
                    .map_or(Value::NIL, Value::deref_container)
            })
            .collect())
    }
}
