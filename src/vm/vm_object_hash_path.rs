//! The keys of a chained store (`%h{1}{2}{3} = v`) at the levels that are object
//! hashes (`my %h{Int}`, #24002): such a level files its entries under the
//! `.WHICH` of the key and remembers the key object.

use super::*;
use crate::value::ValueMap;
use crate::vm::vm_var_assign_bind_path::subscript_peek_step;

/// Whether `index` names one entry, so that it can be converted to a key object.
// Cost: O(1).
fn is_single_key(index: &Value) -> bool {
    match index.view() {
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Whatever | ValueView::Nil | ValueView::Junction { .. } => false,
        _ => !index.is_range(),
    }
}

impl Interpreter {
    /// Walk the chain `indices` below `root` without storing, and respell the
    /// key of every level that is an object hash as that hash files it. The
    /// answer holds the key object of each such level; a level the store will
    /// create is judged by the container it will create there.
    ///
    /// Refuses a key that the hash does not take, before anything is stored.
    // Cost: O(d) steps, d = depth, plus the conversion of each object key.
    pub(super) fn object_hash_path_keys(
        &mut self,
        root: Option<Value>,
        indices: &[Value],
        positional: &[bool],
        keys: &mut [String],
    ) -> Result<Vec<Option<Value>>, RuntimeError> {
        let mut objects = vec![None; keys.len()];
        let mut current = root.clone();
        for level in 0..keys.len() {
            let Some(container) = current.take().map(|c| c.deref_container()) else {
                break;
            };
            let container = crate::vm::vm_storage_backed_instance::storage_backed_step_target(
                &container,
                positional[level],
            )
            .unwrap_or(container);
            let container = container.descalarize();
            let element_type = match container.view() {
                ValueView::Hash(map) => {
                    if let Some(key_type) = &map.key_type
                        && is_single_key(&indices[level])
                    {
                        let key_type = key_type.clone();
                        let key = indices[level].deref_container();
                        let key = loan_env!(self, prepare_object_hash_key(&key_type, key))?;
                        keys[level] = crate::runtime::utils::value_which_key(&key);
                        objects[level] = Some(key);
                    }
                    map.value_type.clone()
                }
                ValueView::Array(items, _) => items.value_type.clone(),
                _ => break,
            };
            let Some(&next_positional) = positional.get(level + 1) else {
                break;
            };
            let held = {
                let _structure = root
                    .as_ref()
                    .and_then(crate::vm::vm_var_deferred_token::chain_read_guard);
                subscript_peek_step(container, &keys[level], positional[level])
            };
            current = Some(match held {
                Some(held) if held.with_deref(Self::holds_a_level) => held,
                _ => Self::fresh_element_container(element_type.as_deref(), next_positional),
            });
        }
        Ok(objects)
    }

    /// The key that `hash` files the entry of `key` under, and the key object to
    /// remember with it when `hash` is an object hash.
    // Cost: O(k), k = length of the key's text.
    pub(super) fn hash_store_key<'k>(
        hash: &crate::value::HashData,
        key: &'k Value,
    ) -> (String, Option<&'k Value>) {
        if hash.key_type.is_some() {
            (crate::runtime::utils::value_which_key(key), Some(key))
        } else {
            (Value::hash_key_encode(key), None)
        }
    }

    /// Whether a chained store steps into `held` instead of replacing it.
    // Cost: O(1).
    fn holds_a_level(held: &Value) -> bool {
        !matches!(held.view(), ValueView::Nil | ValueView::Package(_))
    }
}

/// Remember `object` as the key that `hash` files under `key`.
// Cost: O(1).
pub(super) fn record_key_object(
    hash: &mut crate::value::HashData,
    key: &str,
    object: Option<&Value>,
) {
    if let Some(object) = object {
        hash.original_keys
            .get_or_insert_with(ValueMap::default)
            .insert(key.to_string(), object.clone());
    }
}
