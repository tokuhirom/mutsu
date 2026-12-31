//! `%h.BIND-KEY` / `%h.ASSIGN-KEY` element-container helpers for the
//! `CallMethodMut` fast arms in `vm_call_method_mut_ops.rs`.
//!
//! Raku's hash elements are Scalar containers. `BIND-KEY` replaces the
//! element's container with whatever it is handed: a variable's container
//! (writable through either name) or a bare value (no container at all, so a
//! later `ASSIGN-KEY` on that key dies with "Cannot assign to an immutable
//! value"). mutsu models the first as a shared `ContainerRef` cell and the
//! second as a *read-only* cell (`ContainerCell::new_readonly`), so the
//! read-only-ness lives on the entry itself and vanishes with it.

use super::*;

impl Interpreter {
    /// Replace an existing scalar held by a metadata-bearing bound element
    /// with the aggregate needed for a chained lvalue, checking the source
    /// cell before the chain mutates it.
    // Cost: O(1) plus the source cell's type check.
    pub(crate) fn prepare_bound_cell_for_chained_store(
        &mut self,
        slot: &mut Value,
        positional: bool,
    ) -> Result<(), RuntimeError> {
        let ValueView::ContainerRef(cell) = slot.view() else {
            return Ok(());
        };
        let cell = cell.clone();
        if crate::value::lookup_cell_constraint(&cell).is_none() && cell.default_value().is_none() {
            return Ok(());
        }
        let current = cell.load();
        let is_aggregate = matches!(
            (current.deref_container().view(), positional),
            (ValueView::Array(..), true) | (ValueView::Hash(..), false)
        );
        if !is_aggregate {
            let aggregate = (if positional {
                Value::real_array_unassigned(Vec::new())
            } else {
                Value::hash(crate::value::ValueMap::default())
            })
            .itemize_for_element_store();
            let aggregate = self.element_store_through_cell(&cell, aggregate)?;
            cell.store(aggregate);
        }
        Ok(())
    }

    /// The cell a `%h.BIND-KEY($k, <src>)` installs for key `$k`:
    ///
    /// - a writable source variable (`%h.BIND-KEY($k, $x)`): `$x`'s own cell,
    ///   promoting `$x` to one (recorded in `install` for the caller to write
    ///   back) when it is not boxed yet;
    /// - a value that already is a container (an `is rw` return): that cell;
    /// - anything else — a literal, an expression, or a read-only source such
    ///   as a sigilless `\value` parameter bound to a literal
    ///   (Array::Sparse's `BIND-POS(\value)` forwards exactly that): a
    ///   read-only cell.
    ///
    // Cost: O(1) (one env probe, two readonly-registry probes).
    pub(crate) fn bind_key_source_cell(
        &mut self,
        source_var: Option<&str>,
        value: &Value,
        install: &mut Option<(String, Value)>,
    ) -> crate::gc::Gc<crate::value::ContainerCell> {
        if let Some(var_name) = source_var {
            // The name can lead to a variable that the source hides (#25828).
            if let Some(cell) = self.bind_source_container(var_name)
                && (value.names_container() || {
                    let held = Value::container_ref(cell.clone());
                    held.names_missing_element()
                        || crate::value::identity::values_identical(&held, value)
                })
            {
                return cell;
            }
            if !self.name_is_readonly_binding(var_name) {
                let cell = self.promote_bind_source_cell(var_name, value.clone());
                *install = Some((var_name.to_string(), Value::container_ref(cell.clone())));
                return cell;
            }
        }
        if let ValueView::ContainerRef(cell) = value.view() {
            return cell.clone();
        }
        // An element that does not exist stays a place to store to.
        if value.names_missing_element() {
            return crate::gc::Gc::new(crate::value::ContainerCell::new(value.clone()));
        }
        crate::gc::Gc::new(crate::value::ContainerCell::new_readonly(value.clone()))
    }

    /// The container a `:=` element bind of the variable `source_name` takes
    /// when the variable is boxed already: the one the variable is bound to,
    /// not the binding cell its frame shares with the routines that use it,
    /// which a later `$y := ...` reseats (#25162).
    ///
    // Cost: O(c), c = binding cells chained in front of the value cell, plus
    // one env probe.
    pub(crate) fn bind_source_container(
        &self,
        source_name: &str,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        let source = self.env().get(source_name)?;
        let ValueView::ContainerRef(cell) = source.view() else {
            return None;
        };
        Some(match Self::binding_cell_of(source) {
            Some(_) => Self::value_cell_of(&cell),
            None => cell.clone(),
        })
    }

    /// The fresh cell a `:=` element bind (`%h<k> := $y`, `@a[0] := $y`)
    /// promotes the not-yet-boxed source variable `source_name` into, holding
    /// its current `value`. The cell becomes the variable's container, so it
    /// carries the variable's declared `of` constraint and `is default`: a
    /// `Nil` stored through any alias of it then resets to that default or
    /// type object rather than `Any` (#11618).
    ///
    // Cost: O(1) (two name-keyed metadata probes).
    pub(crate) fn promote_bind_source_cell(
        &mut self,
        source_name: &str,
        value: Value,
    ) -> crate::gc::Gc<crate::value::ContainerCell> {
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(value));
        self.register_container_cell_constraint_for_name(
            &Value::container_ref(cell.clone()),
            source_name,
        );
        cell
    }

    /// The metadata-bearing cell at one actual aggregate slot. `positional`
    /// comes from the subscript syntax, so scalar variables holding Arrays or
    /// Hashes use the same lookup as sigiled variables.
    // Cost: O(1) plus index/key conversion.
    pub(crate) fn element_cell_with_metadata(
        &self,
        container: &Value,
        idx: &Value,
        positional: bool,
    ) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        if !crate::value::cell_metadata_possible() && !crate::value::readonly_cells_possible() {
            return None;
        }
        let idx = match idx.view() {
            ValueView::Array(items, _) if items.len() == 1 => items[0].clone(),
            ValueView::Array(..) => return None,
            _ => idx.clone(),
        };
        let slot = match container.view() {
            ValueView::Array(items, _) if positional => items
                .get(crate::vm::vm_var_multidim_helpers::index_to_usize(&idx)?)
                .cloned(),
            ValueView::Hash(map) if !positional => {
                let key = if map.key_type.is_some() {
                    crate::runtime::utils::value_which_key(&idx)
                } else {
                    idx.to_string_value()
                };
                map.map.get(&key).cloned()
            }
            _ => None,
        }?;
        let ValueView::ContainerRef(cell) = slot.view() else {
            return None;
        };
        // A QuantHash `.values` weight cell routes the store to the
        // QuantHash's weight (#20890).
        (cell.is_readonly()
            || crate::value::lookup_cell_constraint(&cell).is_some()
            || cell.default_value().is_some()
            || (cell.may_have_side_edges() && crate::value::quanthash_weight_ref(&cell).is_some()))
        .then(|| cell.clone())
    }

    /// The value a plain element assignment of `val` through `cell` stores. An
    /// element `:=`-bound to a variable IS that variable's container, so the
    /// container's own `is default` and `of` constraint decide it, not the
    /// aggregate's: `Nil` resets to the cell's default (or its type object) and
    /// anything else is type-checked against the cell (#11810).
    ///
    // Cost: O(1) plus the type check of `val` against the cell's constraint.
    pub(crate) fn element_store_through_cell(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        val: Value,
    ) -> Result<Value, RuntimeError> {
        if cell.is_readonly() {
            return Err(Self::refuse_element_store(cell.load()).storing(val));
        }
        let val = if val.is_nil() {
            self.cell_nil_reset_value(cell)
        } else {
            val
        };
        self.coerce_container_cell_store(cell, val)
    }

    /// `cell`, the container of an element that was asked for: the Array or Hash
    /// itself when the element was bound to one (`@l[2] := @v`).
    // Cost: O(1).
    pub(super) fn bound_aggregate_or_cell(cell: Value) -> Value {
        if let ValueView::ContainerRef(held) = cell.view()
            && held.is_readonly()
        {
            let held = held.load();
            let is_container = match held.view() {
                ValueView::Array(_, kind) => kind.is_real_array() && !kind.is_itemized(),
                ValueView::Hash(_) => !held.is_immutable_map(),
                _ => false,
            };
            if is_container {
                return held;
            }
        }
        cell
    }

    /// Refuse `ASSIGN-KEY` on a key whose entry was bound to a bare value.
    ///
    // Cost: O(1) (one hash probe).
    pub(crate) fn check_assign_key_writable(
        map: &crate::value::HashData,
        key: &str,
    ) -> Result<(), RuntimeError> {
        if let Some(entry) = map.map.get(key)
            && let ValueView::ContainerRef(cell) = entry.view()
            && cell.is_readonly()
        {
            return Err(RuntimeError::immutable_value());
        }
        Ok(())
    }

    /// The bare value `@name[idx] = v` targets, when an element was bound to one
    /// (`@a.BIND-POS($i, 42)`, #10924) — the positional twin of
    /// [`Self::hash_element_readonly_bound`].
    ///
    // Cost: O(1) in the common program (one flag load); else one env probe and
    // one element read per index of the subscript.
    pub(crate) fn array_element_readonly_bound(
        &self,
        place: StorePlace,
        var_name: &str,
        idx: &Value,
    ) -> Option<Value> {
        if !crate::value::readonly_cells_possible() || !var_name.starts_with('@') {
            return None;
        }
        Self::readonly_bound_array_element(self.place_env_get(place, var_name)?, idx)
    }

    /// [`Self::array_element_readonly_bound`] for the array `container` itself,
    /// however an expression reached it (`g()[0] = v`, `$o.a[0] = v`). A bound
    /// `Proxy` is a container of its own: it takes the store.
    // Cost: O(1) in the common program (one flag load); else one element read
    // per index of the subscript.
    pub(crate) fn readonly_bound_array_element(container: &Value, idx: &Value) -> Option<Value> {
        if !crate::value::readonly_cells_possible() {
            return None;
        }
        let container = container.deref_container();
        let ValueView::Array(items, _) = container.descalarize().view() else {
            return None;
        };
        let readonly_at = |i: usize| match items.get(i)?.view() {
            ValueView::ContainerRef(cell) if cell.is_readonly() => refused(cell.load()),
            _ => None,
        };
        let int_index = |v: &Value| match v.view() {
            ValueView::Int(i) => usize::try_from(i).ok(),
            _ => None,
        };
        match idx.view() {
            // A slice (`@a[0, 1] = ...`) is refused as soon as one of its
            // elements is.
            ValueView::Array(indices, _) => {
                indices.iter().filter_map(int_index).find_map(readonly_at)
            }
            ValueView::Range(from, to) => {
                let last = to.min(items.len() as i64 - 1);
                (from.max(0)..=last).find_map(|i| readonly_at(i as usize))
            }
            _ => int_index(idx).and_then(readonly_at),
        }
    }

    /// The bare value `%name{idx} = v` targets, when an entry was bound to one
    /// (`%h.BIND-KEY($k, 42)`), which raku refuses with "Cannot assign to an
    /// immutable value".
    ///
    // Cost: O(1) (one flag load) in the common program; else one env probe and
    // one hash probe per key.
    pub(crate) fn hash_element_readonly_bound(
        &self,
        place: StorePlace,
        var_name: &str,
        idx: &Value,
    ) -> Option<Value> {
        if !crate::value::readonly_cells_possible() || !var_name.starts_with('%') {
            return None;
        }
        Self::readonly_bound_hash_entry(self.place_env_get(place, var_name)?, idx)
    }

    /// [`Self::hash_element_readonly_bound`] for the hash `container` itself,
    /// however an expression reached it (`g()<k> = v`).
    // Cost: O(1) (one flag load) in the common program; else one hash probe per
    // key.
    pub(crate) fn readonly_bound_hash_entry(container: &Value, idx: &Value) -> Option<Value> {
        if !crate::value::readonly_cells_possible() {
            return None;
        }
        let container = container.deref_container();
        let ValueView::Hash(map) = container.descalarize().view() else {
            return None;
        };
        let readonly_at = |idx: &Value| {
            let key = if map.key_type.is_some() {
                crate::runtime::utils::value_which_key(idx)
            } else {
                idx.to_string_value()
            };
            match map.map.get(&key)?.view() {
                ValueView::ContainerRef(cell) if cell.is_readonly() => refused(cell.load()),
                _ => None,
            }
        };
        match idx.view() {
            // A slice (`%h<a b> = ...`) is refused as soon as one of its
            // entries is.
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                items.iter().find_map(readonly_at)
            }
            _ => readonly_at(idx),
        }
    }
}

/// `bound` as the value a store into the element it is bound to must refuse,
/// unless it is a `Proxy`.
// Cost: O(1).
fn refused(bound: Value) -> Option<Value> {
    (!bound.is_proxy_value()).then_some(bound)
}
