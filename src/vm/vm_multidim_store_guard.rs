//! The store of a multi-dimensional subscript (`@a[3;1] = 1`) into a named
//! container, and what keeps the other threads out of it meanwhile (ADR-0068).
//!
//! The walk mutates the levels in place, so it holds the structure guard of the
//! root and of every row on its way, as the chained store `@a[3][1] = 1` does: a
//! read of a row that was handed out (`@a[3]`) is keyed on that row alone
//! (#26104). Code of the user must not run
//! under that guard: a subscript that is code (`@a[3;*-1]`) is asked for its
//! index first, and a level that is an object or a `Proxy` and a type that a
//! `where` may check are stored without the guard.

use super::*;
use crate::value::container_lock::{
    ContainerRowGuard, container_node_addr, multi_mutator_threads_live,
};
use crate::vm::vm_var_deferred_token::chain_read_guard;

/// The methods by which an object of the program's takes part in a store below
/// it. Without one of them the store is refused.
const SUBSCRIPT_METHODS: [&str; 8] = [
    "AT-KEY",
    "AT-POS",
    "ASSIGN-KEY",
    "ASSIGN-POS",
    "BIND-KEY",
    "BIND-POS",
    "EXISTS-KEY",
    "EXISTS-POS",
];

impl Interpreter {
    /// Mutate the container held by `var_name` in place, then write the result
    /// back to every store that holds it.
    ///
    /// The mutation runs against an owned copy rather than a `&mut` into env,
    /// because the assignment needs `&mut self` (WhateverCode dimensions call
    /// back into the interpreter).
    ///
    /// When the variable is bound to a shared container cell — e.g. it was
    /// assigned by a sub/closure that captured the outer variable, leaving a
    /// `ContainerRef` in both env and locals — the write goes THROUGH the cell,
    /// so it is visible to every holder; mutating the env snapshot would only
    /// touch a copy and silently drop the write.
    ///
    /// `itemize_undef_root`: a container this assignment had to autovivify into
    /// a `$` scalar is held by a Scalar container, so it itemizes — the same
    /// rule the single-subscript autoviv applies (`fresh_autoviv_container`).
    /// A sigil already constrains `@x` / `%h`, which never itemize.
    pub(super) fn mutate_named_container(
        &mut self,
        code: &CompiledCode,
        var_name: &str,
        target_slot: Option<u32>,
        itemize_undef_root: bool,
        f: impl FnOnce(&mut Self, &mut Value) -> Result<(), RuntimeError>,
    ) -> Result<(), RuntimeError> {
        let old_type_info = self
            .env()
            .get(var_name)
            .cloned()
            .and_then(|v| self.types.container_type_metadata(&v));

        let container_cell = match self.env().get(var_name).map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => Some(cell.clone()),
            _ => self
                .resolved_local(code, target_slot, var_name)
                .and_then(|v| match v.view() {
                    ValueView::ContainerRef(cell) => Some(cell.clone()),
                    _ => None,
                }),
        };
        // Another thread must not find the variable empty meanwhile, so the
        // store works on what the cell holds and leaves it there.
        if let Some(cell) = &container_cell
            && crate::value::container_lock::multi_mutator_threads_live()
        {
            let mut contents = cell.load();
            let root_was_undef = itemize_undef_root
                && matches!(contents.view(), ValueView::Nil | ValueView::Package(..))
                && !var_name.starts_with(['@', '%']);
            let r = f(self, &mut contents);
            if root_was_undef {
                contents = contents.itemize_for_element_store();
            }
            cell.store(contents);
            return r;
        }
        if let Some(cell) = container_cell {
            // Move the contents out of the guard so the assignment can borrow
            // `&mut self` without also holding a borrow tied to `self` through
            // the cell.
            let mut inner = cell.lock().unwrap_or_else(|e| e.into_inner());
            let mut contents = std::mem::replace(&mut *inner, Value::NIL);
            drop(inner);
            let root_was_undef = itemize_undef_root
                && matches!(contents.view(), ValueView::Nil | ValueView::Package(..))
                && !var_name.starts_with(['@', '%']);
            let r = f(self, &mut contents);
            // What a `$` variable holds is one item, a container made for it too.
            if root_was_undef {
                contents = contents.itemize_for_element_store();
            }
            cell.store(contents);
            return r;
        }

        if self.env().contains_key(var_name) {
            let mut container = self.env().get(var_name).cloned().unwrap_or(Value::NIL);
            let root_was_undef = itemize_undef_root
                && matches!(container.view(), ValueView::Nil | ValueView::Package(..))
                && !var_name.starts_with(['@', '%']);
            f(self, &mut container)?;
            if root_was_undef {
                container = container.itemize_for_element_store();
            }
            self.env_mut().insert(var_name.to_string(), container);
        } else if let Some(mut container) = self.resolved_local(code, target_slot, var_name) {
            // The variable lives only in the locals slot (no env entry yet).
            // Without this arm the mutation would be dropped on the floor.
            f(self, &mut container)?;
            self.update_resolved_local(code, target_slot, var_name, &container);
            return Ok(());
        }

        // Also sync the updated container into the Interpreter locals slot (if any)
        // so that a later locals write-through does not restore the stale
        // pre-assignment copy from locals into env. Without this, shaped
        // array element writes like `@a[i;j] = v` can be silently lost
        // before a closure captures the env (e.g. `start { ... }`).
        if let Some(updated) = self.env().get(var_name).cloned() {
            self.update_resolved_local(code, target_slot, var_name, &updated);
        }

        // Re-register container type metadata if Arc pointer changed. Hashes
        // embed metadata in `HashData`, so the re-tagged value must be written
        // back (no-op Arc for array/instance side-table containers).
        if let Some(info) = old_type_info
            && let Some(updated) = self.env().get(var_name).cloned()
        {
            let tagged = self.tag_container_metadata(updated, info);
            self.env_mut().insert(var_name.to_string(), tagged.clone());
            self.update_resolved_local(code, target_slot, var_name, &tagged);
        }

        Ok(())
    }

    /// The structure guard of `root`, the value of the variable, and of the rows
    /// that `dims` reach below it, for a store at
    /// `dims` and for the reads that prepare it. `None` until a second VM
    /// mutator thread exists, when this thread holds a guard already, and when
    /// the walk may run code of the user.
    // Cost: O(1) until a second mutator thread exists; then O(d * E) expected,
    // d = `dims`, E = elements that a slice selects.
    pub(super) fn multi_dim_store_guard(
        &self,
        root: &Value,
        dims: &[Value],
    ) -> Option<ContainerRowGuard> {
        if !multi_mutator_threads_live() || !dims.iter().all(is_plain_subscript) {
            return None;
        }
        let guard = ContainerRowGuard::acquire(
            || chain_read_guard(root),
            |depth| {
                // The last subscript selects elements, not rows.
                let above = dims
                    .get(..depth + 1)
                    .filter(|above| above.len() < dims.len())?;
                keys_of_rows(root, above)
            },
        )?;
        self.levels_are_plain(root, dims).then_some(guard)
    }

    /// `dims` with the code among them (`*-1`) replaced by the indexes it
    /// answers, so that the store itself runs no code. `before` leads from
    /// `root` to the level of the first one. With `in_list` an index comes in a
    /// list, since a dimension that is code makes the store a slice. Unchanged until a second VM
    /// mutator thread exists, and from the first slice or unusual level on.
    // Cost: O(1) until a second mutator thread exists; then O(d) per dimension
    // that is code, d = levels above it, plus one call of it.
    pub(super) fn settled_code_dims(
        &mut self,
        root: &Value,
        before: &[Value],
        mut dims: Vec<Value>,
        in_list: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let is_code = |dim: &Value| matches!(dim.view(), ValueView::Sub(_));
        let holds_code = |dim: &Value| match dim.view() {
            ValueView::Array(items, kind) => !kind.is_lazy() && items.iter().any(is_code),
            _ => is_code(dim),
        };
        if !multi_mutator_threads_live() || !dims.iter().any(holds_code) {
            return Ok(dims);
        }
        let mut path = before.to_vec();
        for dim in &mut dims {
            if holds_code(dim) {
                let Some(len) = len_of_level(root, &path) else {
                    break;
                };
                let asked = match dim.view() {
                    ValueView::Array(items, _) => items.to_vec(),
                    _ => vec![dim.clone()],
                };
                let mut indexes = Vec::with_capacity(asked.len());
                for index in asked {
                    indexes.push(match is_code(&index) {
                        true => self.call_sub_value(index, vec![Value::int(len)])?,
                        false => index,
                    });
                }
                *dim = match indexes.as_slice() {
                    [index] if !in_list => index.clone(),
                    _ => Value::array(indexes),
                };
            }
            path.push(match dim.view() {
                ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
                _ => dim.clone(),
            });
        }
        Ok(dims)
    }

    /// Whether a store at `dims` of `level` meets arrays, hashes and missing
    /// levels only, none with a type of the user's.
    // Cost: O(d) for single subscripts; O(E) for a slice that selects E elements.
    fn levels_are_plain(&self, level: &Value, dims: &[Value]) -> bool {
        let level = level.deref_container().into_descalarized();
        let Some((dim, rest)) = dims.split_first() else {
            return !matches!(level.view(), ValueView::Proxy { .. });
        };
        let builtin = |ty: Option<&str>| ty.is_none_or(|ty| self.is_core_element_type(ty));
        let below = |element: &Value| self.levels_are_plain(element, rest);
        match level.view() {
            ValueView::Nil | ValueView::Package(..) => true,
            ValueView::Array(items, kind) => {
                !kind.is_lazy()
                    && builtin(items.value_type.as_deref())
                    && match selected_indexes(dim, items.len()) {
                        Some(picked) => picked.filter_map(|i| items.get(i)).all(below),
                        None => items.iter().all(below),
                    }
            }
            ValueView::Hash(map) => {
                builtin(map.value_type.as_deref())
                    && builtin(map.key_type.as_deref())
                    && match elements_of_key(&map, dim) {
                        Some(mut named) => named.all(below),
                        None => map.values().all(below),
                    }
            }
            // A store below a plain value is refused.
            ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Str(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::Complex(..)
            | ValueView::Bool(_)
            | ValueView::Enum { .. } => true,
            ValueView::Instance { class_name, .. } => {
                self.types
                    .user_declared_classes
                    .contains(class_name.as_str())
                    && crate::builtins::native_base::subclass_payload(&level).is_none()
                    && SUBSCRIPT_METHODS.iter().all(|method| {
                        self.types
                            .registry()
                            .class_has_user_method_readonly(class_name.as_str(), method)
                            == Some(false)
                    })
            }
            _ => false,
        }
    }

    /// Whether `ty`, the element type of a container, is a core one, whose
    /// check runs no code of the user.
    // Cost: O(l), l = length of the name.
    fn is_core_element_type(&self, ty: &str) -> bool {
        if let Some((container, of)) = ty.strip_suffix(']').and_then(|ty| ty.split_once('[')) {
            return matches!(container, "Array" | "Hash")
                && self.is_core_element_type(container)
                && of.split(',').all(|ty| self.is_core_element_type(ty.trim()));
        }
        match ty {
            "Int" | "Str" | "Num" | "Bool" | "Rat" | "Any" | "Mu" => {
                self.types.subsets_keep_core_names()
            }
            "Array" | "Hash" | "List" | "Positional" | "Associative" => {
                !self.types.user_declared_classes.contains(ty)
            }
            _ => crate::runtime::native_types::is_native_array_element_type(ty),
        }
    }
}

/// What the guards over the rows that `path` leads to from `root` are keyed on.
/// `None` when there is no row. The caller holds the stripes of the levels
/// above them.
// Cost: O(d) for single subscripts, d = `path`; O(E) for slices through levels
// of E elements.
fn keys_of_rows(root: &Value, path: &[Value]) -> Option<Vec<Option<usize>>> {
    let mut rows = vec![root.clone()];
    for dim in path {
        rows = rows
            .iter()
            .flat_map(|row| rows_at(&row.deref_container().into_descalarized(), dim))
            .collect();
    }
    let mut keys = Vec::new();
    for row in &rows {
        let row = row.descalarize();
        if let ValueView::ContainerRef(cell) = row.view() {
            keys.push(Some(crate::gc::Gc::as_ptr(&cell) as usize));
        }
        keys.push(container_node_addr(
            &row.deref_container().into_descalarized(),
        ));
    }
    (!rows.is_empty()).then_some(keys)
}

/// The indexes below `len` that `dim`, a whole number or a range or a list of
/// them, selects. `None` for any other subscript.
// Cost: O(n) for a list of n indexes, else O(1).
fn selected_indexes(dim: &Value, len: usize) -> Option<impl Iterator<Item = usize>> {
    let end = i64::try_from(len).ok()?;
    let (range, list) = match dim.view() {
        ValueView::Int(i) => (i..i.saturating_add(1), Vec::new()),
        ValueView::Range(from, to) => (from..to.saturating_add(1), Vec::new()),
        ValueView::RangeExcl(from, to) => (from..to, Vec::new()),
        ValueView::Array(items, kind) if !kind.is_lazy() => {
            let index = |item: &Value| match item.view() {
                ValueView::Int(i) => Some(i),
                _ => None,
            };
            (0..0, items.iter().map(index).collect::<Option<Vec<i64>>>()?)
        }
        _ => return None,
    };
    let range = range.start.max(0)..range.end.min(end);
    Some(
        range
            .chain(list.into_iter().filter(move |i| (0..end).contains(i)))
            .filter_map(|i| usize::try_from(i).ok()),
    )
}

/// What `dim`, a single subscript, names in `map`: the element under its text
/// and, for a hash with keys of any type, the one under its identity. `None`
/// for a subscript that may select several elements. An element beside the
/// named one may be of any shape, so looking at all of them would answer for a
/// level that the store does not touch.
// Cost: O(l) expected, l = length of the key.
fn elements_of_key<'a>(
    map: &'a crate::value::HashData,
    dim: &Value,
) -> Option<impl Iterator<Item = &'a Value>> {
    if matches!(dim.view(), ValueView::Whatever) || !is_plain_key(dim) {
        return None;
    }
    let by_text = map.get(Value::hash_key_encode(dim).as_str());
    let by_identity = map
        .key_type
        .is_some()
        .then(|| map.get(crate::runtime::utils::value_which_key(dim).as_str()))
        .flatten();
    Some(by_text.into_iter().chain(by_identity))
}

/// The elements of `level` that `dim` may select: those of a whole number, a
/// range or a list of them, or of a single key; all for any other.
// Cost: O(1) expected for a single subscript; O(s) for s whole numbers; else
// O(n), n = elements.
fn rows_at(level: &Value, dim: &Value) -> Vec<Value> {
    match (level.view(), dim.view()) {
        (ValueView::Array(items, _), _) => match selected_indexes(dim, items.len()) {
            Some(picked) => picked.filter_map(|i| items.get(i).cloned()).collect(),
            None => items.iter().cloned().collect(),
        },
        (ValueView::Hash(map), _) => match elements_of_key(&map, dim) {
            Some(named) => named.cloned().collect(),
            None => map.values().cloned().collect(),
        },
        _ => Vec::new(),
    }
}

/// The elements of the level that the single subscripts `path` lead to from
/// `root`, 0 for a missing one; `None` for a level that is no array or hash.
// Cost: O(d), d = `path`.
fn len_of_level(root: &Value, path: &[Value]) -> Option<i64> {
    let mut held = chain_read_guard(root);
    let mut level = root.deref_container().into_descalarized();
    for key in path {
        let next = match (level.view(), key.view()) {
            (ValueView::Nil | ValueView::Package(..), _) => return Some(0),
            (ValueView::Array(items, kind), ValueView::Int(i)) if !kind.is_lazy() => {
                items.get(usize::try_from(i).ok()?).cloned()
            }
            (ValueView::Hash(map), _) => elements_of_key(&map, key)?.next().cloned(),
            _ => return None,
        };
        // A thread holds one guard at a time.
        drop(held);
        let Some(next) = next else {
            return Some(0);
        };
        held = chain_read_guard(&next);
        level = next.deref_container().into_descalarized();
    }
    let len = match level.view() {
        ValueView::Nil | ValueView::Package(..) => Some(0),
        ValueView::Array(items, kind) if !kind.is_lazy() => i64::try_from(items.len()).ok(),
        _ => None,
    };
    drop(held);
    len
}

/// Whether `dim` is a number, a string, a `*`, a range of them or a list of
/// numbers and strings.
// Cost: O(n), n = elements of a list.
fn is_plain_subscript(dim: &Value) -> bool {
    match dim.view() {
        ValueView::Whatever
        | ValueView::Range(..)
        | ValueView::RangeExcl(..)
        | ValueView::RangeExclStart(..)
        | ValueView::RangeExclBoth(..) => true,
        ValueView::GenericRange { start, end, .. } => is_plain_key(start) && is_plain_key(end),
        ValueView::Array(items, kind) => !kind.is_lazy() && items.iter().all(is_plain_key),
        ValueView::Seq(items) => items.iter().all(is_plain_key),
        _ => is_plain_key(dim),
    }
}

/// Whether `key` is a number or a string, also as an enum value or as `<2>`.
// Cost: O(1).
fn is_plain_key(key: &Value) -> bool {
    matches!(
        key.view(),
        ValueView::Int(_)
            | ValueView::BigInt(_)
            | ValueView::Str(_)
            | ValueView::Num(_)
            | ValueView::Rat(..)
            | ValueView::FatRat(..)
            | ValueView::Bool(_)
            | ValueView::Whatever
            | ValueView::Enum { .. }
    ) || super::vm_comparison_order_ops::is_allomorph(key)
}
