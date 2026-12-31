//! A copy of a whole tree of containers, for the code that renders one
//! (`.gist`, `.raku`, `.Str`, `.join`, ...).
//!
//! A renderer walks the containers nested in its receiver too, and runs user
//! code on the way (`.gist` of an object among the elements), so it can hold
//! no stripe. [`super::container_read::shared_snapshot`] protects only the
//! outermost node: in `(@a, @a).gist` that is the List, and `@a` would still be
//! walked while another thread restructures it (ADR-0068).

use super::container_lock::{ContainerStructGuard, multi_mutator_threads_live};
use super::container_read::{array_held_as, hash_held_as, shared_snapshot};
use crate::value::{Value, ValueView};
use rustc_hash::FxHashMap;

/// How deep the copy goes. A deeper tree is rendered live.
const MAX_DEPTH: usize = 200;

/// Why a tree has no copy: it is nested too deeply.
struct NoCopy;

struct TreeCopy {
    /// Only what a gist shows of a long Array is wanted.
    gist: bool,
    /// The copies of the containers met so far, by object id. The copy of
    /// an ancestor still holds the original's elements; a container that holds
    /// itself holds the copy of itself once it is finished.
    copies: FxHashMap<u64, Value>,
}

/// `value` with every Array and Hash in it replaced by a copy that no other
/// thread can reach; `gist` cuts long Arrays down to what a gist renders of
/// them. `None` -- read the value itself -- until a second mutator thread
/// exists, and for a value that holds no container.
// Cost: O(1) until a second mutator thread exists; then O(t), t = nodes of the
// tree, each container once, which the rendering walks anyway.
#[inline]
pub fn rendered_copy(value: &Value, gist: bool) -> Option<Value> {
    if !multi_mutator_threads_live() || value.is_str_value() {
        return None;
    }
    copy_tree(value, gist)
}

/// [`rendered_copy`] once another thread may write to what `value` holds.
// Cost: as `rendered_copy`.
#[inline(never)]
fn copy_tree(value: &Value, gist: bool) -> Option<Value> {
    let mut tree = TreeCopy {
        gist,
        copies: FxHashMap::default(),
    };
    tree.copy(value, 0).ok().flatten()
}

impl TreeCopy {
    /// The copy of `value`; `None` when it holds no container to copy.
    // Cost: O(t), t = nodes under `value` that were not copied yet.
    fn copy(&mut self, value: &Value, depth: usize) -> Result<Option<Value>, NoCopy> {
        if depth > MAX_DEPTH {
            return Err(NoCopy);
        }
        Ok(match value.view() {
            ValueView::Array(..) | ValueView::Hash(..) => Some(self.copy_node(value, depth)?),
            ValueView::ContainerRef(cell) => {
                let held = cell.load();
                self.copy(&held, depth + 1)?.map(|held| {
                    let cell = crate::gc::Gc::new(cell.with_same_rules(held));
                    match value.container_ref_is_itemized() {
                        true => Value::container_ref_itemized(cell),
                        false => Value::container_ref(cell),
                    }
                })
            }
            ValueView::Scalar(inner) => self.copy(inner, depth + 1)?.map(Value::scalar),
            ValueView::Pair(key, held) => self
                .copy(held, depth + 1)?
                .map(|held| Value::pair(key.clone(), held)),
            ValueView::ValuePair(key, held) => {
                let new_key = self.copy(key, depth + 1)?;
                let new_held = self.copy(held, depth + 1)?;
                (new_key.is_some() || new_held.is_some()).then(|| {
                    Value::value_pair(
                        new_key.unwrap_or_else(|| key.clone()),
                        new_held.unwrap_or_else(|| held.clone()),
                    )
                })
            }
            ValueView::Slip(items) => {
                let mut items = items.to_vec();
                self.copy_all(items.iter_mut(), depth)?
                    .then(|| Value::slip(items))
                    .map(|slip| match value.slip_is_itemized() {
                        true => slip.item(),
                        false => slip,
                    })
            }
            _ => None,
        })
    }

    /// Replace each of `items` that holds a container by its copy. Whether
    /// there was one.
    // Cost: O(t), t = nodes under `items`.
    fn copy_all<'a>(
        &mut self,
        items: impl Iterator<Item = &'a mut Value>,
        depth: usize,
    ) -> Result<bool, NoCopy> {
        let mut changed = false;
        for item in items {
            if let Some(copy) = self.copy(item, depth + 1)? {
                *item = copy;
                changed = true;
            }
        }
        Ok(changed)
    }

    /// The copy of the Array or Hash `node`, taken under its stripe, with its
    /// elements copied in turn once the stripe is released.
    // Cost: O(t), t = nodes under `node` that were not copied yet.
    fn copy_node(&mut self, node: &Value, depth: usize) -> Result<Value, NoCopy> {
        // A snapshot of a container is that container: the two share the id.
        let id = match node.view() {
            ValueView::Array(data, _) => data.which_id.get(),
            ValueView::Hash(data) => data.which_id.get(),
            _ => return Ok(node.clone()),
        };
        if let Some(copy) = self.copies.get(&id) {
            return Ok(held_as(copy, node));
        }
        let head = if self.gist {
            let _structure = ContainerStructGuard::acquire_for(None, node);
            super::gist::array_head(node)
        } else {
            None
        };
        // No snapshot is taken while this thread holds a stripe: a leaf read,
        // which renders nothing.
        let copy = match head.or_else(|| shared_snapshot(node)) {
            Some(copy) => copy,
            None => return Err(NoCopy),
        };
        self.copies.insert(id, copy.clone());
        // The boxed elements of a native array are numbers and strings.
        let mut items = match copy.view() {
            ValueView::Array(data, _) if !data.has_native_backing() => data.items().to_vec(),
            _ => Vec::new(),
        };
        if self.copy_all(items.iter_mut(), depth)? {
            copy.with_array_inplace(|data, _| *data.items_mut() = items);
        }
        let mut entries: Vec<(String, Value)> = match copy.view() {
            ValueView::Hash(data) => data
                .map
                .iter()
                .map(|(key, held)| (key.clone(), held.clone()))
                .collect(),
            _ => Vec::new(),
        };
        if self.copy_all(entries.iter_mut().map(|(_, held)| held), depth)?
            && let ValueView::Hash(data) = copy.view()
        {
            // SAFETY: only this copy's own tree holds the node, no other
            // thread, and no borrow into it is live.
            let data = unsafe { crate::value::gc_contents_mut(&data) };
            for (key, held) in entries {
                if let Some(slot) = data.map.get_mut(&key) {
                    *slot = held;
                }
            }
        }
        Ok(copy)
    }
}

/// `copy`, held the way `original` holds its node (itemized or not).
// Cost: O(1).
fn held_as(copy: &Value, original: &Value) -> Value {
    match (copy.view(), original.view()) {
        (ValueView::Array(data, _), ValueView::Array(_, kind)) => {
            array_held_as(original, data.clone(), kind)
        }
        (ValueView::Hash(data), ValueView::Hash(_)) => hash_held_as(original, data.clone()),
        _ => copy.clone(),
    }
}
