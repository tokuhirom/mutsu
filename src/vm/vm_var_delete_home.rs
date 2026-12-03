//! The temporary env view `:delete` runs over.
//!
//! The delete handler (`exec_delete_index_named_op_inner`) resolves its
//! container out of `env[var_name]` and writes it back by name. A variable
//! whose container does not live there as a plain Hash/Array (a scalar-held
//! one in a local slot, a compunit's file-scope `@`/`%`, an `our` variable, a
//! `:=`-bound cell, a for-bound Scalar wrapper, a `Mixin`, a lazy array) is
//! therefore exposed in env for the duration of the op ([`Interpreter::enter_delete_home`])
//! and handed back to its real home afterwards ([`Interpreter::exit_delete_home`]).
//!
//! One type owns that dance so the handler is "enter, delete, exit"; replacing
//! the by-name reads of the inner handler with a resolved container (ADR-14632
//! follow-up, #14701) then only has to change this type.

use super::*;
use crate::value::ContainerCell;
use crate::vm::StorePlace;

/// What [`Interpreter::enter_delete_home`] changed in env, to be undone by
/// [`Interpreter::exit_delete_home`].
pub(super) struct DeleteHome {
    /// Where the op finds its container: the declaring slot of a local, else
    /// the name. A compunit's file-scope or an `our` variable is always `Named`.
    pub(super) place: StorePlace,
    pre_delete_len: Option<usize>,
    unit_cell: Option<crate::gc::Gc<ContainerCell>>,
    saved_env_entry: Option<Option<Value>>,
    our_key: Option<String>,
    saved_our_env_entry: Option<Option<Value>>,
    bound_cell: Option<crate::gc::Gc<ContainerCell>>,
    mixin_overrides: Option<crate::value::MixinOverrides>,
}

impl Interpreter {
    /// Expose the container of `var_name` in env for `:delete`.
    // Cost: O(1) beyond the lazy-array reify of `reify_array_for_index`
    // (bounded by the touched index) and the slot sync.
    pub(super) fn enter_delete_home(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        var_name: &str,
        mut place: StorePlace,
    ) -> Result<DeleteHome, RuntimeError> {
        let var_name = var_name.to_string();
        // ADR-0039 slice 1: `var_name` may be a compunit's own file-scope
        // `@`/`%` (its authoritative storage is the cell in `unit_lexicals`,
        // not `env[var_name]` — that key can hold a completely unrelated
        // same-named binding, the loading scope's own `my %items`). Unlike
        // the `:=`-bound-cell handling further down (which LEAVES the cell
        // installed afterwards, correct for a real bind alias), this must
        // instead temporarily seed env with the cell's inner container,
        // run the op, write the mutated result back through the cell, and
        // then RESTORE env to whatever it held before — leaving the cell in
        // env here would wrongly make this name resolve to the module's
        // container from outside the module too, undoing the isolation this
        // ADR establishes.
        let unit_cell = self.unit_lexical_container_cell_at(&var_name, slot);
        // The `our`-package twin of the unit-lexical case: an `our %h`/`our @a`
        // of the running routine's own package is stored under the
        // package-qualified mirror in `our_vars`, while `env[%h]` holds the
        // loading scope's own same-named binding. Same seed / run / write-back /
        // restore dance, because this op resolves its container out of env by
        // name rather than through `env_root_descended_mut` (which already
        // prefers the mirror). Mutually exclusive with `unit_cell`: a
        // compunit's file-scope `my` wins over a same-named package variable,
        // matching the read-side precedence in `get_env_with_main_alias`.
        let our_key = match unit_cell {
            Some(_) => None,
            None => self.our_package_container_key(&var_name),
        };
        // Both redirect the name to a store other than the declaring slot, so
        // the op resolves it by name.
        if unit_cell.is_some() || our_key.is_some() {
            place = StorePlace::Named;
        }
        // Dual store: a scalar-held container (`my $h = {...}; $h<a>:delete`)
        // keeps its container in the local slot and leaves the env mirror at the
        // `my`-declaration seed (a type object). A `Slot` place reads and
        // mutates the slot itself; only a `Named` target resolves its container
        // out of env, where it must be seeded from the authoritative slot first
        // (as the sibling element-assignment handler does) or the op reads
        // `Any` and the closing sync writes that `Any` over the variable.
        if place == StorePlace::Named {
            self.seed_env_from_scalar_slot(code, slot, &var_name);
        }
        // A lazy-tailed Array (ADR-19760) reifies the touched indices in
        // place, and keeps its length below (its tail is still beyond it).
        let tailed_root = self
            .place_env_get(place, &var_name)
            .map(Value::deref_container)
            .filter(|root| {
                root.with_array_inplace(|data, _| data.is_lazy())
                    .unwrap_or(false)
            });
        if let (Some(root), Some(index)) = (&tailed_root, self.stack.last().cloned()) {
            self.reify_array_for_index(root, &index)?;
        }
        // A lazy array's reified prefix has a live tail beyond it, so
        // deleting its LAST touched slot must NOT shrink the array the way
        // `trim_trailing_array_holes` shrinks a genuinely finite one (raku:
        // `@a[2]:delete` on `1,2,4...Inf` leaves `@a[2]` an `Any` hole,
        // `@a[3]` still `8` -- the array does not lose an element). Record
        // the reified prefix's length now, before `exec_delete_index_named_op_inner`
        // runs and (for a plain Array) may trim a trailing hole off; restored
        // below if trimming shortened it.
        let pre_delete_len = tailed_root
            .as_ref()
            .and_then(|root| root.with_array_inplace(|data, _| data.len()));
        let saved_env_entry = unit_cell.as_ref().map(|cell| {
            let saved = self.env().get(&var_name).cloned();
            let inner = cell.load();
            self.env_mut().insert(var_name.clone(), inner);
            saved
        });
        let saved_our_env_entry = our_key.as_ref().map(|key| {
            let saved = self.env().get(&var_name).cloned();
            let inner = self.get_our_var(key).unwrap_or(Value::NIL);
            self.env_mut().insert(var_name.clone(), inner);
            saved
        });
        let bound_cell = match self.place_env_get(place, &var_name).map(Value::view) {
            Some(ValueView::ContainerRef(cell)) => Some(cell.clone()),
            _ => None,
        };
        if let Some(ref cell) = bound_cell {
            let inner = cell.load();
            self.place_env_insert(place, &var_name, inner);
        }
        // A for-bound scalar can retain both a shared cell and a Scalar
        // wrapper around the aggregate.  The delete machinery below mutates
        // the concrete Hash/Array representation, so expose that payload in
        // the temporary env mirror just as the ContainerRef branch above
        // does.  The backing aggregate remains shared with the binding.
        if let Some(value) = self.place_env_get(place, &var_name).cloned()
            && !matches!(value.view(), ValueView::Hash(..) | ValueView::Array(..))
            && value.with_deref(|inner| {
                matches!(
                    inner.descalarize().view(),
                    ValueView::Hash(..) | ValueView::Array(..)
                )
            })
        {
            let concrete = value.with_deref(|inner| inner.descalarize().clone());
            self.place_env_insert(place, &var_name, concrete);
        }
        // A `%h but R` / `@a but R` mixin wraps its container in a `Mixin`, which
        // none of the container arms below recognise: `:delete` silently did
        // nothing and returned Nil. Where a composed role supplies the subscript
        // protocol itself the inner dispatch calls it (see the Mixin arm in
        // `exec_delete_index_named_op_inner`); otherwise the delete belongs to the
        // wrapped container, so unwrap it into env for the duration of the op and
        // re-wrap afterwards. Unwrapping — rather than reimplementing the delete
        // for mixins — keeps every bit of bookkeeping working unchanged, because
        // all of it (`__mutsu_deleted_index::`, trailing-hole trimming, the
        // container-metadata re-tag) is keyed by the *variable name*, which the
        // unwrap does not change.
        let mixin_overrides = match self.place_env_get(place, &var_name).cloned() {
            Some(value) => match value.view() {
                ValueView::Mixin(inner, overrides)
                    if !self.mixin_role_has_method(&value, "DELETE-KEY")
                        && !self.mixin_role_has_method(&value, "DELETE-POS") =>
                {
                    let inner = inner.as_ref().clone();
                    let overrides = overrides.as_ref().clone();
                    self.place_env_insert(place, &var_name, inner);
                    Some(overrides)
                }
                _ => None,
            },
            None => None,
        };
        Ok(DeleteHome {
            place,
            pre_delete_len,
            unit_cell,
            saved_env_entry,
            our_key,
            saved_our_env_entry,
            bound_cell,
            mixin_overrides,
        })
    }

    /// Hand the container `:delete` mutated in env back to its real home and
    /// restore what [`Self::enter_delete_home`] displaced.
    // Cost: O(1), plus the pad of a lazy array's trimmed prefix.
    pub(super) fn exit_delete_home(
        &mut self,
        code: &CompiledCode,
        slot: Option<u32>,
        var_name: &str,
        home: DeleteHome,
    ) {
        let var_name = var_name.to_string();
        let DeleteHome {
            place,
            pre_delete_len,
            unit_cell,
            saved_env_entry,
            our_key,
            saved_our_env_entry,
            bound_cell,
            mixin_overrides,
        } = home;
        // A lazy-tailed Array (ADR-19760) keeps the positions of its tail: a
        // trailing-hole trim of its reified prefix is padded back in place.
        if let Some(min_len) = pre_delete_len
            && let Some(root) = self
                .place_env_get(place, &var_name)
                .map(Value::deref_container)
        {
            root.with_array_inplace(|arr, _| {
                while arr.len() < min_len {
                    arr.push_gap(Value::package(crate::symbol::wk::any()));
                }
            });
        }
        if let Some(overrides) = mixin_overrides
            && let Some(mutated) = self.place_env_get(place, &var_name).cloned()
        {
            let rewrapped = Value::mixin_with_state(mutated, overrides);
            self.place_env_insert(place, &var_name, rewrapped.clone());
            self.place_write_slot(place, code, slot, &var_name, rewrapped);
        }
        if let Some(cell) = bound_cell {
            if let Some(mutated) = self.place_env_get(place, &var_name).cloned() {
                cell.store(mutated);
            }
            let cell_val = Value::container_ref(cell);
            self.place_env_insert(place, &var_name, cell_val.clone());
            self.place_write_slot(place, code, slot, &var_name, cell_val);
        }
        if let Some(key) = our_key {
            if let Some(mutated) = self.env().get(&var_name).cloned() {
                self.our_mirror_store_preserving_identity(&key, &mutated);
            }
            // Restore whatever the bare env key held before the seed — see
            // the `unit_cell` restore below for why leaving the package
            // container installed there would undo the isolation.
            match saved_our_env_entry.flatten() {
                Some(v) => {
                    self.env_mut().insert(var_name.clone(), v);
                }
                None => {
                    self.env_mut().remove(&var_name);
                }
            }
        }
        if let Some(cell) = unit_cell {
            if let Some(mutated) = self.env().get(&var_name).cloned() {
                cell.store(mutated);
            }
            // `saved_env_entry` is `Some(_)` whenever `unit_cell` is (both
            // guarded by the same `if let Some(cell) = ...` above at seed
            // time), so this `flatten()` recovers the ORIGINAL env entry —
            // `Some(Some(v))` (had one) or `Some(None)` (had none) — not a
            // "did we even seed" flag.
            match saved_env_entry.flatten() {
                Some(v) => {
                    self.env_mut().insert(var_name.clone(), v);
                }
                None => {
                    self.env_mut().remove(&var_name);
                }
            }
        }
    }
}
